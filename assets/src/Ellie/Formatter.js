// Bridges Ellie.Formatter's ports to the format Worker, started on the first
// format so pages that never format don't download elm-format.wasm.
export default {
  start(app) {
    let worker = null;
    let pending = null;
    const send = (outcome) => app.ports.formatted.send(outcome);
    const start = () => {
      const created = new Worker(new URL("./Formatter/worker.js", import.meta.url), { type: "module" });
      created.addEventListener("message", ({ data }) => send(data));
      created.addEventListener("error", (event) => {
        send({ tag: "Failed", source: pending ?? "", message: event.message || "The formatter failed to start." });
        worker = null;
      });
      return created;
    };
    app.ports.format.subscribe((source) => {
      pending = source;
      worker ??= start();
      worker.postMessage({ source });
    });
  },
};
