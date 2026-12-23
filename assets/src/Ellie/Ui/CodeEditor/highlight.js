// Elm code as HTML spans with CodeMirror's token classes, for code shown
// outside an editor (hover card, completion docs). Needs the runmode addon and
// a .cm-s-catppuccin ancestor for colors.
export function highlight(CodeMirror, code) {
  let html = "";
  CodeMirror.runMode(code, "elm", (text, style) => {
    const escaped = text.replace(/[&<>]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;" })[c]);
    html += style ? `<span class="${style.replace(/(^|\s)/g, "$1cm-")}">${escaped}</span>` : escaped;
  });
  return html;
}
