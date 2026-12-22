// Bridges Ellie.Compiler's ports to the compile Worker. The Worker, and with it
// the download of elm.wasm and the package seed, starts with the first compile.
// `onProject` receives the elm.json each compile uses (the editor gives it to
// the language server, so both see the same packages). Elm gets it too, as
// the elm.json to save with a revision.
export default {
  start(app, { onProject } = {}) {
    let worker = null;
    const start = () => {
      worker = new Worker(new URL("./Compiler/worker.js", import.meta.url), { type: "module" });
      worker.addEventListener("message", ({ data }) => {
        if (data.tag === "Project") onProject?.(data.elmJson);
        app.ports.compiled.send(data);
      });
      worker.addEventListener("error", (event) =>
        app.ports.compiled.send({ tag: "Crashed", message: event.message || "The compiler worker failed to start." }),
      );
      return worker;
    };
    app.ports.compileProject.subscribe(({ elm, packages }) => (worker ?? start()).postMessage({ source: elm, packages }));
  },
};
