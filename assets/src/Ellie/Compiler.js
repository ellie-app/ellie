// Bridges Ellie.Compiler's ports to the compile Worker. The Worker, and with it
// the download of elm.wasm and the package seed, starts with the first compile.
// `onProject` receives the elm.json each compile uses (the editor gives it to
// the language server, so both see the same packages). Elm gets it too, as
// the elm.json to save with a revision.

// Elm never finishes some programs. The rest take well under a second on a
// laptop, or a few when it has large packages to compile, so this leaves room
// for the slowest phone. Downloading them doesn't count.
const LIMIT_MS = 60_000;

export default {
  start(app, { onProject } = {}) {
    let worker = null;
    let limit;
    // The next compile gets a new Worker.
    const crash = (message) => {
      clearTimeout(limit);
      worker.terminate();
      worker = null;
      app.ports.compiled.send({ tag: "Crashed", message });
    };
    const start = () => {
      worker = new Worker(new URL("./Compiler/worker.js", import.meta.url), { type: "module" });
      worker.addEventListener("message", ({ data }) => {
        clearTimeout(limit);
        if (data.tag === "Crashed") return crash(data.message);
        // Elm starts on the program right after this.
        if (data.tag === "Project") {
          limit = setTimeout(
            () => crash("Elm was still compiling this program after a minute, so Ellie stopped it."),
            LIMIT_MS,
          );
          onProject?.(data.elmJson);
        }
        app.ports.compiled.send(data);
      });
      worker.addEventListener("error", (event) => crash(event.message || "The compiler worker failed to start."));
      return worker;
    };
    app.ports.compileProject.subscribe(({ elm, path, packages, elmJson }) =>
      (worker ?? start()).postMessage({ source: elm, path, packages, elmJson }),
    );
  },
};
