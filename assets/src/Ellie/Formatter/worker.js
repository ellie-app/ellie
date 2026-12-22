// Module Worker running elm-format.wasm (elm-format 0.8.8, a WASI command
// module): source on stdin, formatted source on stdout, errors on stderr. It
// needs no file system, so each run gets only the three standard streams.
// A syntax error is one line, "Unable to parse file <STDIN>:5:4 To see a
// detailed explanation, run elm make on the file.", so only its position is
// passed on.
//
// Messages in:  { source }
// Messages out: { tag: "Formatted", source, result }
//             | { tag: "Failed", source, message }
import { ConsoleStdout, File, OpenFile, WASI } from "@bjorn3/browser_wasi_shim";

const ARGV = ["elm-format", "--stdin", "--elm-version=0.19"];
const encoder = new TextEncoder();
const module = WebAssembly.compileStreaming(fetch(new URL("../../../compiler/elm-format.wasm", import.meta.url)));

self.onmessage = async ({ data: { source } }) => {
  try {
    self.postMessage(format(await module, source));
  } catch (error) {
    self.postMessage({ tag: "Failed", source, message: String(error?.message ?? error) });
  }
};

function format(module, source) {
  const stdout = collect();
  const stderr = collect();
  const wasi = new WASI(ARGV, [], [new OpenFile(new File(encoder.encode(source))), stdout.stream, stderr.stream], {
    debug: false,
  });
  const code = wasi.start(new WebAssembly.Instance(module, { wasi_snapshot_preview1: wasi.wasiImport }));
  if (code === 0) return { tag: "Formatted", source, result: stdout.text() };
  const error = stderr.text().trim();
  const position = error.match(/<STDIN>:(\d+):(\d+)/);
  const message = position
    ? `Syntax error on line ${position[1]}, column ${position[2]}`
    : error || `elm-format exited with ${code}`;
  return { tag: "Failed", source, message };
}

function collect() {
  const decoder = new TextDecoder();
  let text = "";
  return {
    stream: new ConsoleStdout((bytes) => (text += decoder.decode(bytes, { stream: true }))),
    text: () => text + decoder.decode(),
  };
}
