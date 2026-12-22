// elm-language-server's own Web Worker entry (built for VS Code Web): speaks
// LSP over postMessage. See LanguageServer.js for the client side.
import "./shims.js";
// tsyringe needs this installed first; bundling can reorder the server's own
// import of it.
import "reflect-metadata";
import "@elm-tooling/elm-language-server/out/browser/index.js";
