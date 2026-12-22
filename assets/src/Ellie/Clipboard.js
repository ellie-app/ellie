// Bridges Ellie.Clipboard's port. The clipboard API needs a secure context
// (https or localhost); elsewhere the copy fails quietly.
export default {
  start(app) {
    app.ports.copyToClipboard.subscribe((text) => {
      navigator.clipboard?.writeText(text).catch(() => {});
    });
  },
};
