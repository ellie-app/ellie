// Module Worker running elm.wasm (elm 0.19.3 `make`, a WASI command module).
// One WASI instance per compile, over an in-memory filesystem that persists
// between compiles so elm-stuff and package artifacts stay warm:
//
//   /elm.json, /src            the project; its program is the one file in src
//   /elm-stuff/...             written by elm
//   /elm-home/0.19.3/packages  registry.dat, package sources, artifacts.dat
//
// The packages in home.bin are there from the start, compiled. The others a
// project needs come from Ellie's server as source, and elm compiles them along
// with the project. elm itself is offline: what elm.json lists is in place
// before it starts. resolve.js picks the versions.
//
// Messages in:  { source, path, packages: [{ name, version }], elmJson }
//               path is the file elm wants the source in, for its module name.
//               packages are the ones the project asks for. What those need in
//               turn stays at its version in elmJson, the project's last one,
//               if it has one
// Messages out: { tag: "Ready", packages }       once loaded: home.bin's packages,
//                                               [{ name, version, modules }]
//             | { tag: "Downloading" }          the compile waits for packages
//             | { tag: "Project", elmJson }     the elm.json a compile uses
//             | { tag: "Compiled", js, ms }
//             | { tag: "Failed", report }       report = elm's --report=json
//             | { tag: "Crashed", message }
import { ConsoleStdout, Directory, File, OpenFile, PreopenDirectory, WASI } from "@bjorn3/browser_wasi_shim";
import { applicationElmJson, conflicts, resolve } from "./resolve.js";

const PACKAGES = "elm-home/0.19.3/packages";

// The server gives up on GitHub after 30 seconds.
const DOWNLOAD_LIMIT_MS = 60_000;

// browser_wasi_shim reports mtime 0 for every file, and writes timestamps at
// the wrong offsets (38/46/52 instead of 40/48/56). Elm only recompiles a
// module whose source mtime changed, so files we write carry their write time.
class TimedFile extends File {
  constructor(data) {
    super(data);
    this.mtim = BigInt(Date.now()) * 1_000_000n;
  }

  stat() {
    const stat = super.stat();
    const mtim = this.mtim;
    stat.write_bytes = function (view, ptr) {
      view.setBigUint64(ptr, this.dev, true);
      view.setBigUint64(ptr + 8, this.ino, true);
      view.setUint8(ptr + 16, this.filetype);
      view.setBigUint64(ptr + 24, this.nlink, true);
      view.setBigUint64(ptr + 32, this.size, true);
      view.setBigUint64(ptr + 40, mtim, true);
      view.setBigUint64(ptr + 48, mtim, true);
      view.setBigUint64(ptr + 56, mtim, true);
    };
    return stat;
  }
}

const encoder = new TextEncoder();
const decoder = new TextDecoder();
const root = new Directory(new Map());

// The elm.json of every package in elm's home, or on its way there, as a
// promise by "name version". Null for one this compile found it can't have:
// `unavailable` has the server's reason, 404 or 410.
const elmJsons = new Map();
const unavailable = new Map();
let published = null;

// Packages can download while elm.wasm still does.
const elm = WebAssembly.compileStreaming(fetch(new URL("../../../compiler/elm.wasm", import.meta.url)));
const shipped = loadShipped();

// One compile at a time, in the order they were asked for, even when one has to
// wait for packages.
let compiling = Promise.resolve();
let downloading = false;
self.onmessage = ({ data }) => (compiling = compiling.then(() => run(data)));

async function run({ source, path, packages, elmJson: last }) {
  downloading = false;
  for (const id of unavailable.keys()) elmJsons.delete(id);
  unavailable.clear();
  try {
    // Every Elm 0.18 project has this package. Elm 0.19 has elm/core instead.
    if (packages.some(({ name }) => name === "elm-lang/core")) return self.postMessage(elm018Report());
    const sources = { preferred: await preferring(last), published: allVersions, elmJsonOf };
    const versions = await resolve(packages, sources);
    if (!versions) return self.postMessage(await unresolvedReport(packages, sources));
    const elmJson = applicationElmJson(packages, versions);
    const module = await elm;
    self.postMessage({ tag: "Project", elmJson });
    self.postMessage(compile(module, elmJson, versions, path, source));
  } catch (error) {
    self.postMessage(
      error instanceof DownloadError
        ? downloadReport(error.message)
        : { tag: "Crashed", message: String(error?.stack ?? error) },
    );
  }
}

// PACKAGES

// Puts home.bin's packages in place, and answers with their versions by name.
async function loadShipped() {
  const response = await fetch(new URL("../../../compiler/home.bin", import.meta.url));
  const found = unpack(new Uint8Array(await response.arrayBuffer()), "elm-home");
  for (const elmJson of found) elmJsons.set(`${elmJson.name} ${elmJson.version}`, Promise.resolve(elmJson));
  self.postMessage({
    tag: "Ready",
    packages: found.map(({ name, version, "exposed-modules": exposed }) => ({
      name,
      version,
      // A list, or lists grouped under headings.
      modules: Array.isArray(exposed) ? exposed : Object.values(exposed).flat(),
    })),
  });
  return new Map(found.map(({ name, version }) => [name, version]));
}

// The versions the project already has come first, so that a new release never
// changes how it works, and then the ones that take no download.
async function preferring(elmJson) {
  const { direct, indirect } = elmJson ? JSON.parse(elmJson).dependencies : { direct: {}, indirect: {} };
  const ships = await shipped;
  return (name) => [...new Set([direct[name] ?? indirect[name], ships.get(name)])].filter(Boolean);
}

// A package's elm.json, with the package in place by then.
function elmJsonOf(name, version) {
  const id = `${name} ${version}`;
  if (!elmJsons.has(id)) {
    const elmJson = download(`${name}/${version}`, id).then(({ status, bytes }) => {
      if (status === 200) return unpack(bytes, `${PACKAGES}/${name}/${version}`)[0];
      unavailable.set(id, status);
      return null;
    });
    elmJsons.set(id, elmJson);
    // The next compile may have more luck.
    elmJson.catch(() => elmJsons.delete(id));
  }
  return elmJsons.get(id);
}

// Every version of every package there is.
function allVersions() {
  if (!published) {
    published = download("versions", "the list of packages").then(({ bytes }) => JSON.parse(decoder.decode(bytes)));
    published.catch(() => (published = null));
  }
  return published;
}

class DownloadError extends Error {}

async function download(path, what) {
  if (!downloading) self.postMessage({ tag: "Downloading" });
  downloading = true;
  try {
    const response = await fetch(`/api/packages/${path}`, { signal: AbortSignal.timeout(DOWNLOAD_LIMIT_MS) });
    if ([200, 404, 410].includes(response.status)) {
      return { status: response.status, bytes: new Uint8Array(await response.arrayBuffer()) };
    }
  } catch {
    // Offline, or it took too long.
  }
  throw new DownloadError(what);
}

// Puts a bundle's files in a directory, and returns the elm.json files among
// them. home.bin and a package from the server are both
//   [u32 LE manifest length][manifest JSON: [{ path, size }]][bytes...]
function unpack(bundle, directory) {
  const found = [];
  let offset = 4 + new DataView(bundle.buffer).getUint32(0, true);
  for (const { path, size } of JSON.parse(decoder.decode(bundle.subarray(4, offset)))) {
    const bytes = bundle.slice(offset, offset + size);
    offset += size;
    put(`${directory}/${path}`, new File(bytes));
    if (path.split("/").pop() === "elm.json") found.push(JSON.parse(decoder.decode(bytes)));
  }
  return found;
}

// registry.dat, the packages elm knows of, as its Deps/Registry.hs writes them.
// It only has to know the project's.
function registry(versions) {
  const u16 = (n) => [n & 255, n >> 8];
  const u32 = (n) => [...u16(n & 0xffff), ...u16(n >>> 16)];
  const string = (text) => [text.length, ...encoder.encode(text)];
  const entries = [...versions]
    .map(([name, version]) => [...name.split("/"), version])
    .sort(([a, b], [c, d]) => (a === c ? (b < d ? -1 : 1) : a < c ? -1 : 1));
  return new Uint8Array([
    ...u32(entries.length), // of all versions, in 8 bytes
    ...u32(0),
    ...u32(entries.length), // of packages
    ...entries.flatMap(([author, project, version]) => [
      ...string(author),
      ...string(project),
      255, // 2 bytes for each of the version's numbers
      ...version.split(".").flatMap((number) => u16(Number(number))),
      ...u32(0), // of other versions
    ]),
  ]);
}

// REPORTS

// Shaped like elm's own --report=json for a general error.
const failed = (title, message) => ({ tag: "Failed", report: { type: "error", path: "elm.json", title, message } });

const list = (lines) => ({
  bold: false,
  underline: false,
  color: "yellow",
  string: lines.map((line) => line && `    ${line}`).join("\n"),
});

function elm018Report() {
  return failed("ELM 0.18", [
    "This project was written for Elm 0.18, which Ellie can't run anymore. Its code is still here to read and copy.",
  ]);
}

function downloadReport(what) {
  return failed("PACKAGES NOT DOWNLOADED", [
    `Ellie couldn't download ${what} just now. Check your connection, then compile again.`,
  ]);
}

function missingReport(ids, advice) {
  const reasons = ids.map((id) =>
    unavailable.get(id) === 410
      ? `${id} was taken down or changed by its author`
      : `${id} doesn't exist for Elm 0.19`,
  );
  return failed("PACKAGES NOT FOUND", ["Ellie can't get these packages:\n\n", list(reasons), `\n\n${advice}`]);
}

async function unresolvedReport(packages, sources) {
  const asked = packages.map(({ name, version }) => `${name} ${version}`).filter((id) => unavailable.has(id));
  if (asked.length) return missingReport(asked, "Update or remove them in Packages.");

  const found = await conflicts(packages, sources);
  if (found.length) {
    const lines = found.map(({ name, needs }) =>
      needs.map(({ by, constraint }) =>
        by ? `${by} needs ${name} ${constraint}` : `This project has ${name} ${constraint.split(" ")[0]}`,
      ),
    );
    return failed("INCOMPATIBLE PACKAGES", [
      "Some of this project's packages don't work together:\n\n",
      list(lines.flatMap((group, i) => (i ? ["", ...group] : group))),
      "\n\nUpdate or remove some in Packages.",
    ]);
  }

  const gone = [...unavailable.keys()].filter((id) => unavailable.get(id) === 410);
  if (gone.length) return missingReport(gone, "Update or remove the packages that need them in Packages.");
  return failed("INCOMPATIBLE PACKAGES", [
    "Ellie found no versions of this project's packages that work together. Update or remove some in Packages.",
  ]);
}

// ELM

function compile(module, elmJson, versions, path, source) {
  const start = performance.now();
  // The last compile's program may have had another name.
  root.contents.delete("src");
  put(path, new TimedFile(encoder.encode(source)));
  root.contents.delete("out.js");
  // Rewritten only when it changes: a new elm.json makes elm check every
  // package again.
  const current = root.contents.get("elm.json");
  if (!current || decoder.decode(current.data) !== elmJson) {
    put("elm.json", new TimedFile(encoder.encode(elmJson)));
    put(`${PACKAGES}/registry.dat`, new File(registry(versions)));
    // Not told what to make, elm compiles the packages and stops. In one go
    // with the program it writes elm-stuff/0.19.3/d.dat twice, and crashes if it
    // gets to the second time, say at a syntax error, while still at the first.
    elmMake(module, []);
  }

  const { code, stderr } = elmMake(module, [path, "--debug", "--output=out.js", "--report=json"]);
  const ms = performance.now() - start;
  const out = root.contents.get("out.js");
  if (code === 0 && out) return { tag: "Compiled", js: decoder.decode(out.data), ms };
  try {
    return { tag: "Failed", report: parseReport(stderr) };
  } catch {
    return { tag: "Crashed", message: stderr || `elm exited with ${code}` };
  }
}

function elmMake(module, args) {
  let stderr = "";
  const wasi = new WASI(
    ["elm", "make", ...args],
    ["ELM_HOME=/elm-home"],
    [
      new OpenFile(new File([])),
      new ConsoleStdout(() => {}),
      new ConsoleStdout((bytes) => (stderr += decoder.decode(bytes, { stream: true }))),
      new PreopenDirectory("/", root.contents),
    ],
    { debug: false },
  );
  const code = wasi.start(new WebAssembly.Instance(module, { wasi_snapshot_preview1: wasi.wasiImport }));
  return { code, stderr };
}

// elm quotes source lines without escaping their tabs (or any other control
// character), which JSON doesn't allow.
function parseReport(json) {
  return JSON.parse(json.replace(/[\0-\x1f]/g, (c) => `\\u${c.charCodeAt(0).toString(16).padStart(4, "0")}`));
}

function put(path, inode) {
  const parts = path.split("/");
  const name = parts.pop();
  let dir = root;
  for (const part of parts) {
    let next = dir.contents.get(part);
    if (!next) {
      next = new Directory(new Map());
      next.parent = dir; // the shim only links parents passed to the constructor
      dir.contents.set(part, next);
    }
    dir = next;
  }
  dir.contents.set(name, inode);
}
