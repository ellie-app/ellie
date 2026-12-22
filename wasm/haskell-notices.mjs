// Writes the notices for everything compiled into an executable. Run in its
// cabal project's folder, after the build:
//
//   node haskell-notices.mjs <executable> <output>
//
// Packages come with their license. notices/ has the others: the one package
// without, and the C libraries that GHC links in without cabal knowing.
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { format } from "./notices.mjs";

const [executable, output] = process.argv.slice(2);
const plan = JSON.parse(fs.readFileSync("dist-newstyle/cache/plan.json", "utf8"));
const units = new Map(plan["install-plan"].map((unit) => [unit.id, unit]));
const program = [...units.values()].find((unit) => unit["component-name"] === `exe:${executable}`);

const linked = new Set();
const visit = (id) => {
  if (linked.has(id)) return;
  linked.add(id);
  const { depends, components } = units.get(id);
  (depends ?? components.lib.depends).forEach(visit);
};
visit(program.id);

const run = (command, ...args) => execFileSync(command, args, { encoding: "utf8" }).trim();
const store = run("wasm32-wasi-cabal", "path", "--store-dir");
const ghc = path.join(run("wasm32-wasi-ghc", "--print-libdir"), "doc/*");

const notice = (name, pattern = []) => {
  const files = fs.globSync(pattern).filter((file) => /^(licen[cs]e|copying)/i.test(path.basename(file)));
  if (!files.length) files.push(path.join(import.meta.dirname, "notices", `${name}.LICENSE`));
  return { name, text: files.map((file) => fs.readFileSync(file, "utf8")).join("\n\n") };
};

const libraries = [...linked].flatMap((id) => {
  const { type, style, "pkg-name": name, "pkg-version": version, "pkg-src": source } = units.get(id);
  // GHC's license covers its runtime, and system-cxx-std-lib is only a name for
  // the C++ library. Local packages are part of the program.
  if (["rts", "system-cxx-std-lib"].includes(name) || style === "local") return [];
  const folder = type === "pre-existing" ? `${ghc}/${name}-${version}` : `${store}/*/${id}/share/doc`;
  return [notice(`${name} ${version}`, `${folder}/*`)];
});

fs.writeFileSync(
  output,
  format([
    notice(`${executable} ${program["pkg-version"]}`, "upstream/*"),
    notice(plan["compiler-id"].replace("ghc-", "GHC "), `${ghc}/${plan["compiler-id"]}/*`),
    notice("GMP 6.1.2"),
    notice("wasi-libc"),
    ...libraries.sort((a, b) => a.name.localeCompare(b.name)),
  ]),
);
