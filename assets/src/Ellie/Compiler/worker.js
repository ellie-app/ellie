// Module Worker running elm.wasm (elm 0.19.3 `make`, a WASI command module).
// One WASI instance per compile, over an in-memory filesystem that persists
// between compiles so elm-stuff and package artifacts stay warm:
//
//   /elm.json, /src            the project; its program is the one file in src
//   /elm-stuff/...             written by elm
//   /elm-home/0.19.3/packages  registry.dat, package sources, artifacts.dat
//
// elm.json lists the project's direct packages and, as indirect ones, what
// they depend on, resolved from the packages in home.bin. Those are often newer
// than the ones a project was saved with, and then it gets the newer ones, as
// it always has in Ellie. Elm can't download packages here yet, so a project
// needing any other package gets an error report naming them instead of a
// compile.
//
// Messages in:  { source, path, packages: [{ name, version }] }
//               path is the file elm wants the source in, for its module name
// Messages out: { tag: "Ready", packages }       once loaded: home.bin's packages,
//                                               [{ name, version, modules }]
//             | { tag: "Project", elmJson }     the elm.json a compile uses
//             | { tag: "Compiled", js, ms }
//             | { tag: "Failed", report }       report = elm's --report=json
//             | { tag: "Crashed", message }
import { ConsoleStdout, Directory, File, OpenFile, PreopenDirectory, WASI } from "@bjorn3/browser_wasi_shim";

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
const ready = init();

self.onmessage = async ({ data: { source, path, packages } }) => {
  try {
    const { module, root, home } = await ready;
    const project = elmJson(home, packages);
    if (project.json) self.postMessage({ tag: "Project", elmJson: project.json });
    self.postMessage(
      project.missing ? missingReport(project.missing) : compile(module, root, project.json, path, source),
    );
  } catch (error) {
    self.postMessage({ tag: "Crashed", message: String(error?.stack ?? error) });
  }
};

async function init() {
  const [module, bundle] = await Promise.all([
    WebAssembly.compileStreaming(fetch(new URL("../../../compiler/elm.wasm", import.meta.url))),
    fetch(new URL("../../../compiler/home.bin", import.meta.url)).then((response) => response.arrayBuffer()),
  ]);
  const home = new Directory(new Map());
  for (const [path, bytes] of unbundle(new Uint8Array(bundle))) put(home, path, new File(bytes));
  const root = new Directory(new Map([["elm-home", home]]));
  const packages = [...home.contents.get("0.19.3").contents.get("packages").contents]
    .filter(([, author]) => author instanceof Directory)
    .flatMap(([author, projects]) =>
      [...projects.contents].flatMap(([project, versions]) =>
        [...versions.contents.keys()].map((version) => {
          const name = `${author}/${project}`;
          // exposed-modules is a list, or lists grouped under headings.
          const exposed = readElmJson(home, name, version)["exposed-modules"];
          return { name, version, modules: Array.isArray(exposed) ? exposed : Object.values(exposed).flat() };
        }),
      ),
    );
  self.postMessage({ tag: "Ready", packages });
  return { module, root, home };
}

// The installed versions of a package in home.bin.
function versionsOf(home, name) {
  const [author, project] = name.split("/");
  const versions = home.contents.get("0.19.3").contents.get("packages").contents.get(author)?.contents.get(project);
  return versions ? [...versions.contents.keys()] : [];
}

function readElmJson(home, name, version) {
  const [author, project] = name.split("/");
  const file = home.contents
    .get("0.19.3")
    .contents.get("packages")
    .contents.get(author)
    .contents.get(project)
    .contents.get(version)
    .contents.get("elm.json");
  return JSON.parse(decoder.decode(file.data));
}

// "1.0.0 <= v < 2.0.0"
function satisfies(version, constraint) {
  const [, low, lowOp, highOp, high] = constraint.match(/^(\S+) (<=?) v (<=?) (\S+)$/) ?? [];
  if (!low) return false;
  const lowOk = lowOp === "<" ? compareVersions(low, version) < 0 : compareVersions(low, version) <= 0;
  const highOk = highOp === "<" ? compareVersions(version, high) < 0 : compareVersions(version, high) <= 0;
  return lowOk && highOk;
}

function compareVersions(a, b) {
  const [x, y] = [a, b].map((v) => v.split(".").map(Number));
  return x[0] - y[0] || x[1] - y[1] || x[2] - y[2];
}

// The version to use for one a project asks for: the same, or the next one up.
function availableVersion(home, name, version) {
  return versionsOf(home, name)
    .sort(compareVersions)
    .find((candidate) => compareVersions(candidate, version) >= 0);
}

// Direct packages as given, or newer; indirect ones are every package they
// need, transitively, at the home.bin version their constraints allow.
function elmJson(home, packages) {
  const direct = new Map(packages.map(({ name, version }) => [name, availableVersion(home, name, version)]));
  const missing = packages.filter(({ name }) => !direct.get(name));
  if (missing.length) return { missing };

  const indirect = new Map();
  // Every application needs elm/json (for flags and ports), even when none of
  // its packages do.
  const required = { "elm/json": "1.0.0 <= v < 2.0.0" };
  const queue = [["", required], ...[...direct].map(([name, version]) => [name, readElmJson(home, name, version).dependencies])];
  while (queue.length) {
    const [, dependencies] = queue.shift();
    for (const [dependency, constraint] of Object.entries(dependencies)) {
      if (direct.has(dependency) || indirect.has(dependency)) continue;
      const found = versionsOf(home, dependency).find((candidate) => satisfies(candidate, constraint));
      if (!found) return { missing: [{ name: dependency, version: constraint }] };
      indirect.set(dependency, found);
      queue.push([dependency, readElmJson(home, dependency, found).dependencies]);
    }
  }
  const sorted = (map) => Object.fromEntries([...map].sort(([a], [b]) => a.localeCompare(b)));
  return {
    json: JSON.stringify({
      type: "application",
      "source-directories": ["src"],
      "elm-version": "0.19.3",
      dependencies: { direct: sorted(direct), indirect: sorted(indirect) },
      "test-dependencies": { direct: {}, indirect: {} },
    }),
  };
}

// Shaped like elm's own --report=json for a general error.
const failed = (title, message) => ({ tag: "Failed", report: { type: "error", path: "elm.json", title, message } });

function missingReport(missing) {
  // Every Elm 0.18 project has this package. Elm 0.19 has elm/core instead.
  if (missing.some(({ name }) => name === "elm-lang/core")) {
    return failed("ELM 0.18", [
      "This project was written for Elm 0.18, which Ellie can't run anymore. Its code is still here to read and copy.",
    ]);
  }
  const list = missing.map(({ name, version }) => `    ${name} ${version}`).join("\n");
  return failed("PACKAGES NOT DOWNLOADED", [
    "This project needs packages that Ellie can't download yet:\n\n",
    { bold: false, underline: false, color: "yellow", string: list },
    "\n\nFor now only the packages Ellie ships with compile. Remove these, or pick a version Ellie has.",
  ]);
}

// home.bin: [u32 LE manifest length][manifest JSON: [{ path, size }]][bytes...]
function* unbundle(bundle) {
  const length = new DataView(bundle.buffer).getUint32(0, true);
  let offset = 4 + length;
  for (const { path, size } of JSON.parse(decoder.decode(bundle.subarray(4, offset)))) {
    yield [path, bundle.slice(offset, offset + size)];
    offset += size;
  }
}

function compile(module, root, json, path, source) {
  // Rewritten only when it changes: a new elm.json makes elm check every
  // package again.
  const current = root.contents.get("elm.json");
  if (!current || decoder.decode(current.data) !== json) put(root, "elm.json", new TimedFile(encoder.encode(json)));
  // The last compile's program may have had another name.
  root.contents.delete("src");
  put(root, path, new TimedFile(encoder.encode(source)));
  root.contents.delete("out.js");

  let stderr = "";
  const wasi = new WASI(
    ["elm", "make", path, "--debug", "--output=out.js", "--report=json"],
    ["ELM_HOME=/elm-home"],
    [
      new OpenFile(new File([])),
      new ConsoleStdout(() => {}),
      new ConsoleStdout((bytes) => (stderr += decoder.decode(bytes, { stream: true }))),
      new PreopenDirectory("/", root.contents),
    ],
    { debug: false },
  );
  const start = performance.now();
  const code = wasi.start(new WebAssembly.Instance(module, { wasi_snapshot_preview1: wasi.wasiImport }));
  const ms = performance.now() - start;

  const out = root.contents.get("out.js");
  if (code === 0 && out) return { tag: "Compiled", js: decoder.decode(out.data), ms };
  try {
    return { tag: "Failed", report: parseReport(stderr) };
  } catch {
    return { tag: "Crashed", message: stderr || `elm exited with ${code}` };
  }
}

// elm quotes source lines without escaping their tabs (or any other control
// character), which JSON doesn't allow.
function parseReport(json) {
  return JSON.parse(json.replace(/[\0-\x1f]/g, (c) => `\\u${c.charCodeAt(0).toString(16).padStart(4, "0")}`));
}

function put(dir, path, inode) {
  const parts = path.split("/");
  const name = parts.pop();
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
