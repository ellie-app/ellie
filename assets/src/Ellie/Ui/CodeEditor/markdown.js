// Just enough markdown for Elm doc comments: paragraphs, headings, lists,
// indented and fenced code blocks, inline code, emphasis and links (inline and
// reference-style). Relative links resolve against `base` (a package's docs);
// without one they become plain text.
// `highlight(code)` returns HTML for a code block.
const escape = (text) => text.replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

export function renderMarkdown(text, { base, highlight }) {
  const references = new Map();
  const lines = text.split("\n").filter((line) => {
    const reference = line.match(/^\s{0,3}\[([^\]]+)\]:\s*(\S+)/);
    if (reference) references.set(reference[1].toLowerCase(), reference[2]);
    return !reference;
  });
  const href = (url) => escape(base && !/^[a-z]+:/i.test(url) ? new URL(url, base).href : url);
  const link = (label, url) =>
    base || /^[a-z]+:/i.test(url) ? `<a href="${href(url)}" target="_blank" rel="noopener">${label}</a>` : label;
  const inline = (raw) =>
    raw
      .split(/(`[^`]+`)/)
      .map((part) =>
        part.startsWith("`") && part.endsWith("`") && part.length > 1
          ? `<code>${escape(part.slice(1, -1))}</code>`
          : escape(part)
              .replace(/\[([^\]]+)\]\(([^)\s]+)\)/g, (_, label, url) => link(label, url))
              .replace(/\[([^\]]+)\]\[([^\]]*)\]/g, (whole, label, ref) => {
                const url = references.get((ref || label).toLowerCase());
                return url ? link(label, url) : whole;
              })
              .replace(/\*\*([^*]+)\*\*/g, "<strong>$1</strong>")
              .replace(/(^|[\s(])[*_]([^*_]+)[*_](?=[\s).,;:!?]|$)/g, "$1<em>$2</em>"),
      )
      .join("")
      // Inline code inside a link label: [`Debug.toString`](Debug#toString)
      .replace(/\[<code>([^<]+)<\/code>\]\(([^)\s]+)\)/g, (_, label, url) => link(`<code>${label}</code>`, url));

  const blocks = [];
  let i = 0;
  while (i < lines.length) {
    const line = lines[i];
    if (/^\s*$/.test(line)) {
      i += 1;
    } else if (/^```/.test(line)) {
      const code = [];
      for (i += 1; i < lines.length && !/^```/.test(lines[i]); i += 1) code.push(lines[i]);
      i += 1;
      blocks.push(`<pre>${highlight(code.join("\n"))}</pre>`);
    } else if (/^ {4}/.test(line)) {
      const code = [];
      for (; i < lines.length && (/^ {4}/.test(lines[i]) || /^\s*$/.test(lines[i])); i += 1) code.push(lines[i].slice(4));
      blocks.push(`<pre>${highlight(code.join("\n").trimEnd())}</pre>`);
    } else if (/^#{1,6}\s/.test(line)) {
      blocks.push(`<p class="font-semibold">${inline(line.replace(/^#+\s*/, ""))}</p>`);
      i += 1;
    } else if (/^\s*([-*+]|\d+\.)\s/.test(line)) {
      const items = [];
      for (; i < lines.length && /^\s*([-*+]|\d+\.)\s/.test(lines[i]); i += 1) {
        let item = lines[i].replace(/^\s*([-*+]|\d+\.)\s/, "");
        for (; i + 1 < lines.length && /^\s{2,}\S/.test(lines[i + 1]) && !/^\s*([-*+]|\d+\.)\s/.test(lines[i + 1]); i += 1) {
          item += " " + lines[i + 1].trim();
        }
        items.push(`<li>${inline(item)}</li>`);
      }
      blocks.push(`<ul>${items.join("")}</ul>`);
    } else {
      const paragraph = [];
      for (; i < lines.length && !/^\s*$/.test(lines[i]) && !/^(```| {4}|#{1,6}\s|\s*([-*+]|\d+\.)\s)/.test(lines[i]); i += 1) {
        paragraph.push(lines[i].trim());
      }
      blocks.push(`<p>${inline(paragraph.join(" "))}</p>`);
    }
  }
  return blocks.join("");
}
