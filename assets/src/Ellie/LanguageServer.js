// Client for elm-language-server, which runs in its own Worker (see
// LanguageServer/worker.js). One server for Main.elm: it starts once both the
// project's elm.json (from the compiler) and the source (from the editor) are
// known, and restarts when elm.json changes. Package sources come from
// raw.githubusercontent.com and are cached in IndexedDB by the server.
//
//   setProject(elmJson)  the elm.json the compiler last built
//   setSource(text)      Main.elm as it is now
//   describe(line, ch)   what is at a 0-based position, or null:
//                        { name, signature, docs (markdown), docsBase,
//                          link: { label, url } | null }
//   complete(line, ch)   completions there: [{ label, text, filter, sort,
//                          signature, docs, note, edits }], where edits are
//                          more LSP text edits to apply (auto-imports)
import { BrowserMessageReader, BrowserMessageWriter, createMessageConnection } from "vscode-jsonrpc/browser";
import treeSitterWasm from "web-tree-sitter/web-tree-sitter.wasm?url";
import treeSitterElmWasm from "@elm-tooling/elm-language-server/out/tree-sitter-elm.wasm?url";

const ROOT = "ellie://project";
const MAIN = `${ROOT}/src/Main.elm`;
const PACKAGE = /^elm-virtual-file:\/\/package\/([^/]+\/[^/]+)\/([^/]+)\/src\/(.+)\.elm$/;
const encoder = new TextEncoder();

let project = null;
let source = null;
let version = 0;
let server = null; // Promise<{ connection, worker }> once started

export function setProject(elmJson) {
  if (elmJson === project) return;
  project = elmJson;
  restart();
}

export function setSource(text) {
  if (text === source) return;
  const opening = source === null;
  source = text;
  if (opening) return restart();
  // Edits before the server is ready are in the text it opens with.
  server?.then(({ connection }) => {
    version += 1;
    connection.sendNotification("textDocument/didChange", {
      textDocument: { uri: MAIN, version },
      contentChanges: [{ text }],
    });
  });
}

export async function describe(line, character) {
  if (!server) return null;
  const { connection } = await server;
  const position = { textDocument: { uri: MAIN }, position: { line, character } };
  const [hover, definition] = await Promise.all([
    connection.sendRequest("textDocument/hover", position).catch(() => null),
    connection.sendRequest("textDocument/definition", position).catch(() => null),
  ]);
  const markdown = hover?.contents?.value;
  if (!markdown) return null;
  return describeHover(markdown, [definition].flat()[0]);
}

export async function complete(line, character) {
  if (!server) return [];
  const { connection } = await server;
  const result = await connection
    .sendRequest("textDocument/completion", { textDocument: { uri: MAIN }, position: { line, character } })
    .catch(() => null);
  return (Array.isArray(result) ? result : (result?.items ?? [])).map((item) => {
    const { signature, docs } = splitHover(item.documentation?.value ?? "");
    return {
      label: item.label,
      text: item.textEdit?.newText ?? item.insertText ?? item.label,
      filter: item.filterText ?? item.label,
      sort: item.sortText ?? item.label,
      signature,
      docs,
      // "Auto import from module 'Html'"
      note: item.detail ?? null,
      edits: item.additionalTextEdits ?? [],
    };
  });
}

function restart() {
  if (server) server.then(({ worker }) => worker.terminate());
  server = project !== null && source !== null ? boot(project) : null;
}

// Opens Main.elm with the source as it is once the server is ready, so edits
// made while it loads are included.
async function boot(elmJson) {
  const worker = new Worker(new URL("./LanguageServer/worker.js", import.meta.url), { type: "module" });
  const connection = createMessageConnection(new BrowserMessageReader(worker), new BrowserMessageWriter(worker));
  // The server reads project files through the client; packages it fetches
  // itself.
  connection.onRequest("elm/readFile", (uri) => {
    if (uri !== `${ROOT}/elm.json`) throw new Error(`No such file: ${uri}`);
    return [...encoder.encode(elmJson)];
  });
  connection.onRequest("elm/readDirectory", (uri) => (MAIN.startsWith(uri) ? [MAIN] : []));
  connection.onRequest("workspace/configuration", ({ items }) => items.map(() => null));
  connection.onRequest("client/registerCapability", () => null);
  connection.onRequest("window/workDoneProgress/create", () => null);
  for (const method of ["window/showMessage", "textDocument/publishDiagnostics", "$/progress"]) {
    connection.onNotification(method, () => {});
  }
  // Main.elm can only be opened once the server has loaded the project, and
  // this log line is the only sign it has.
  const loaded = new Promise((resolve) =>
    connection.onNotification("window/logMessage", ({ message }) => {
      if (message.startsWith("Done parsing all files")) resolve();
    }),
  );
  connection.listen();

  await connection.sendRequest("initialize", {
    processId: null,
    rootUri: ROOT,
    workspaceFolders: [{ uri: ROOT, name: "project" }],
    capabilities: {
      textDocument: {
        hover: { contentFormat: ["markdown"] },
        completion: { completionItem: { documentationFormat: ["markdown"], snippetSupport: false } },
      },
    },
    initializationOptions: {
      elmJsonFiles: [`${ROOT}/elm.json`],
      treeSitterWasmUri: new URL(treeSitterWasm, location.href).href,
      treeSitterElmWasmUri: new URL(treeSitterElmWasm, location.href).href,
      // Ellie compiles and reports errors itself.
      disableElmLSDiagnostics: true,
      elmReviewDiagnostics: "off",
    },
  });
  connection.sendNotification("initialized", {});
  await loaded;
  version += 1;
  connection.sendNotification("textDocument/didOpen", {
    textDocument: { uri: MAIN, languageId: "elm", version, text: source },
  });
  return { connection, worker };
}

// The server's hover is markdown:
//
//   ```elm
//   div : List (Attribute msg) -> List (Html msg) -> Html msg
//   ```
//   ---
//   ```elm
//   div
//   ```
//   Represents a generic container…
//
// Completion items document themselves the same way.
function splitHover(markdown) {
  const [head, ...rest] = markdown.split(/\n---\n/);
  const signature = head.match(/```elm\n([\s\S]*?)\n```/)?.[1].trim() ?? null;
  const docs = rest
    .join("\n---\n")
    .replace(/^\s*```elm\n[\s\S]*?\n```\n?/, "")
    .trim();
  return { signature, docs };
}

function describeHover(markdown, definition) {
  const { signature, docs } = splitHover(markdown);
  if (!signature) return null;
  const name = nameOf(signature);
  const location = PACKAGE.exec(definition?.uri ?? definition?.targetUri ?? "");
  if (!location) return { name, signature, docs, docsBase: null, link: null };
  const [, pkg, pkgVersion, path] = location;
  const module = path.replaceAll("/", ".");
  const docsBase = `https://package.elm-lang.org/packages/${pkg}/${pkgVersion}/`;
  return {
    name,
    signature,
    docs,
    docsBase,
    link: { label: `${module}.${name}`, url: `${docsBase}${module.replaceAll(".", "-")}#${name}` },
  };
}

// "fromInt : Int -> String", "type alias Model = …", "type Msg = …"
function nameOf(signature) {
  const words = signature.split(/\s+/);
  if (words[0] === "type") return words[1] === "alias" ? words[2] : words[1];
  return words[0].replace(/^\(|\)$/g, "");
}
