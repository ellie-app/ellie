// The browser has to compile and format exactly like native elm and elm-format
// (on the PATH, at the versions in mise.toml). These tests run the app's own
// workers, with the files in assets/compiler, and compare.
//
//   mix wasm.test
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { after, describe, test } from "node:test";

const assets = path.resolve(import.meta.dirname, "../../assets");

// The parts of a browser the workers use.
globalThis.fetch = async (url) =>
  new Response(fs.readFileSync(url), { headers: { "content-type": "application/wasm" } });

const compile = await startWorker("Compiler");
const format = await startWorker("Formatter");

// Loads a worker into this process. The function it returns sends a message
// and resolves to the worker's replies; the last one is the result.
async function startWorker(name) {
  let replies = [];
  const self = { postMessage: (reply) => replies.push(reply) };
  globalThis.self = self;
  await import(path.join(assets, "src/Ellie", name, "worker.js"));
  return async (message) => {
    globalThis.self = self;
    replies = [];
    await self.onmessage({ data: message });
    return replies;
  };
}

// ELM

const shipped = JSON.parse(read("../packages/elm.json")).dependencies.direct;

// What a program uses besides the packages a new project starts with. The
// worker works out the indirect ones.
const uses = {
  "elm-css.elm": ["rtfeldman/elm-css"],
  "elm-ui.elm": ["mdgriffith/elm-ui"],
  "http.elm": ["elm/http", "elm/json"],
  "svg.elm": ["elm/svg"],
};

const project = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), "ellie-parity-")));
fs.mkdirSync(path.join(project, "src"));
after(() => fs.rmSync(project, { recursive: true }));

describe("elm make", () => {
  const main = "src/Main.elm";
  const packages = (names) => names.map((name) => ({ name, version: shipped[name] }));
  const basics = packages(["elm/browser", "elm/core", "elm/html"]);
  const counter = read("programs/counter.elm");

  for (const [directory, tag] of [["programs", "Compiled"], ["errors", "Failed"]]) {
    for (const file of fs.readdirSync(path.join(import.meta.dirname, directory))) {
      test(`${directory}/${file}`, async () => {
        const source = read(`${directory}/${file}`);
        const replies = await compile({ source, path: main, packages: [...basics, ...packages(uses[file] ?? [])] });
        const result = replies.at(-1);
        assert.equal(result.tag, tag, JSON.stringify(result.report ?? result.message));
        assertSame(result.js ?? JSON.stringify(result.report, null, 2), nativeMake(elmJsonIn(replies), source, main));
      });
    }
  }

  test("a module that isn't Main", async () => {
    const source = counter.replace("module Main", "module Page.Home");
    const replies = await compile({ source, path: "src/Page/Home.elm", packages: basics });
    assertSame(replies.at(-1).js, nativeMake(elmJsonIn(replies), source, "src/Page/Home.elm"));
  });

  test("packages older than the ones Ellie has", async () => {
    const replies = await compile({
      source: counter,
      path: main,
      packages: basics.map(({ name }) => ({ name, version: "1.0.0" })),
    });
    assert.equal(replies.at(-1).tag, "Compiled");
    assert.deepEqual(
      JSON.parse(elmJsonIn(replies)).dependencies.direct,
      Object.fromEntries(basics.map(({ name, version }) => [name, version])),
    );
  });

  test("a package newer than the one Ellie has", async () => {
    const [{ tag, report }] = await compile({
      source: counter,
      path: main,
      packages: [...basics, { name: "elm/json", version: "9.0.0" }],
    });
    assert.equal(tag, "Failed");
    assert.match(JSON.stringify(report.message), /elm\/json 9\.0\.0/);
  });
});

function elmJsonIn(replies) {
  return replies.find((reply) => reply.tag === "Project").elmJson;
}

// The JavaScript, or the error report.
function nativeMake(elmJson, source, main) {
  fs.rmSync(path.join(project, "src"), { recursive: true });
  fs.mkdirSync(path.dirname(path.join(project, main)), { recursive: true });
  fs.writeFileSync(path.join(project, "elm.json"), elmJson);
  fs.writeFileSync(path.join(project, main), source);
  // Without files elm only resolves the packages. Doing that and compiling in
  // one go, it writes elm-stuff/0.19.3/d.dat twice and can trip over its lock.
  run("elm", ["make"]);
  const { status, stderr } = run("elm", ["make", main, "--debug", "--output=out.js", "--report=json"]);
  if (status === 0) return fs.readFileSync(path.join(project, "out.js"), "utf8");
  // In the browser the project is at the root. elm leaves tabs unescaped.
  return JSON.stringify(JSON.parse(stderr.replaceAll(project, "").replaceAll("\t", "\\t")), null, 2);
}

// ELM-FORMAT

describe("elm-format", () => {
  const sources = {
    "messy code": `module Main exposing (main,  Model,update)
import Html exposing (..)
import Browser
import Html.Events exposing (onClick)
type alias Model = {count:Int,   name : String}
type Msg = Increment|Decrement   | Rename String
main = Browser.sandbox {init=init,update=update,view=view}
init : Model
init = {count=0,name="x"}
update msg model = case msg of
  Increment -> {model|count=model.count+1}
  Decrement -> { model | count = model.count - 1 }
  Rename n->let
     trimmed = String.trim n
   in {model|name=trimmed}
view model = div [] [button [onClick Decrement] [text "-"], div [] [ text (String.fromInt model.count) ],button [onClick Increment] [text "+"]]
-- trailing comment
compose = List.map (\\x->x*2) >> List.filter (\\x -> x>3)   <| [1,2,3]
`,
    "Unicode and CRLF":
      'module Main exposing (..)\r\n\r\n{-| Grüße 👋 -}\r\ngreeting : String\r\ngreeting =  "héllo — wörld ✓"\r\nc = \'λ\'\r\nhex = 0xFF\r\nf = 1.5e3\r\n',
    "no module line": 'import Html\nmain=Html.text   "hi"\n',
    "Elm 0.18 syntax": "module Main exposing (..)\n\nsame x' = x'\n",
    "doc comments and multiline strings":
      'module Main exposing\n  ( a\n  , b\n  )\n{-| Module docs\n\n@docs a, b\n-}\na = """multi\nline\n"""\nb : { x : Int } -> Int\nb r = r.x\n',
    "an empty file": "",
  };
  for (const directory of ["programs", "errors", "../../assets/src"]) {
    for (const file of fs.readdirSync(path.join(import.meta.dirname, directory), { recursive: true })) {
      if (file.endsWith(".elm")) sources[path.join(directory, file)] = read(`${directory}/${file}`);
    }
  }

  for (const [name, source] of Object.entries(sources)) {
    test(name, async () => {
      const result = (await format({ source })).at(-1);
      assertSame(result.result ?? result.message, nativeFormat(source));
    });
  }
});

// The formatted code, or the worker's wording of the error.
function nativeFormat(source) {
  const { status, stdout, stderr } = run("elm-format", ["--stdin", "--elm-version=0.19"], source);
  if (status === 0) return stdout;
  const [, line, column] = stderr.match(/<STDIN>:(\d+):(\d+)/);
  return `Syntax error on line ${line}, column ${column}`;
}

// HELPERS

function read(file) {
  return fs.readFileSync(path.join(import.meta.dirname, file), "utf8");
}

function run(command, args, input) {
  const result = spawnSync(command, args, { cwd: project, input, encoding: "utf8" });
  if (result.error) throw result.error;
  return result;
}

// Compiled programs are thousands of lines, so show only the first that differs.
function assertSame(actual, native) {
  if (actual === native) return;
  const [ours, theirs] = [actual, native].map((text) => text.split("\n"));
  let line = 0;
  while (ours[line] === theirs[line]) line++;
  assert.fail(`Line ${line + 1} differs\n  browser: ${ours[line]}\n  native:  ${theirs[line]}`);
}
