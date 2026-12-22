// Packs the packages in elm.json, downloaded and compiled by native elm, into
// the one file assets/src/Ellie/Compiler/worker.js unpacks:
//
//   [u32 LE manifest length][manifest JSON: [{ path, size }]][bytes...]
//
// Paths are relative to ELM_HOME. The artifacts.dat native elm writes is byte
// for byte what elm.wasm writes, so the browser never compiles a package.
//
//   node bundle.mjs <output>.bin     also writes <output>.LICENSE
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { format } from "../notices.mjs";

// A new ELM_HOME each time, so nothing but these packages gets in.
const project = fs.mkdtempSync(path.join(os.tmpdir(), "ellie-packages-"));
const home = path.join(project, "home");
fs.copyFileSync(path.join(import.meta.dirname, "elm.json"), path.join(project, "elm.json"));

// elm downloads and compiles the packages before it asks which files to make.
const { error, stderr } = spawnSync("elm", ["make", "--report=json"], {
  cwd: project,
  env: { ...process.env, ELM_HOME: home },
  encoding: "utf8",
});
if (error) throw error;
if (JSON.parse(stderr).title !== "NO INPUT") throw new Error(stderr);

// What compiling against a package takes, and its license.
const packed = /(^|\/)(registry\.dat|elm\.json|artifacts\.dat|LICENSE|src\/.+)$/;
const files = fs
  .readdirSync(home, { recursive: true, withFileTypes: true })
  .filter((entry) => entry.isFile())
  .map((entry) => path.relative(home, path.join(entry.parentPath, entry.name)))
  .filter((file) => packed.test(file))
  .sort()
  .map((file) => ({ path: file, bytes: fs.readFileSync(path.join(home, file)) }));
const notices = files
  .filter((file) => file.path.endsWith("/elm.json"))
  .map((file) => {
    const { name, version } = JSON.parse(file.bytes);
    return { name: `${name} ${version}`, text: fs.readFileSync(path.join(home, path.dirname(file.path), "LICENSE"), "utf8") };
  });
fs.writeFileSync(process.argv[2].replace(/\.bin$/, ".LICENSE"), format(notices));
fs.rmSync(project, { recursive: true });

const manifest = Buffer.from(JSON.stringify(files.map(({ path, bytes }) => ({ path, size: bytes.length }))));
const length = Buffer.alloc(4);
length.writeUInt32LE(manifest.length);
fs.writeFileSync(process.argv[2], Buffer.concat([length, manifest, ...files.map(({ bytes }) => bytes)]));
