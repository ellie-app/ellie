// Completions from the language server, in CodeMirror's show-hint popup. They
// open while typing a name or after a ".", and on Ctrl-Space; the selected
// one's documentation shows beside the list. Costs no network: the server
// answers from the package sources it already loaded for hovers.
import { highlight } from "./highlight.js";
import { renderMarkdown } from "./markdown.js";

const NAME = /[\w']/;
const LIMIT = 50;

export function attachAutocomplete(cm, { CodeMirror, complete }) {
  const docs = document.createElement("div");
  docs.className =
    "ellie-hover ellie-completion-docs cm-s-catppuccin fixed z-50 hidden max-h-72 w-96 max-w-[calc(100vw-1rem)] overflow-auto overscroll-contain rounded-md bg-ctp-mantle text-sm text-ctp-text shadow-lg outline-1 outline-ctp-surface1";
  document.body.appendChild(docs);

  const hideDocs = () => docs.classList.add("hidden");
  const showDocs = (item, element) => {
    if (!item.signature && !item.docs && !item.note) return hideDocs();
    const code = (text) => highlight(CodeMirror, text);
    docs.innerHTML = [
      item.signature && `<pre class="px-3 py-2 whitespace-pre-wrap">${code(item.signature)}</pre>`,
      item.note && `<p class="px-3 py-2 text-xs text-ctp-subtext0"></p>`,
      item.docs && `<div class="ellie-hover-docs px-3 py-2">${renderMarkdown(item.docs, { base: null, highlight: code })}</div>`,
    ]
      .filter(Boolean)
      .join("");
    const note = docs.querySelector("p.text-xs");
    if (note) note.textContent = item.note;
    docs.querySelectorAll(":scope > * + *").forEach((section) => section.classList.add("border-t", "border-ctp-surface0"));
    docs.classList.remove("hidden");
    // Beside the list, on whichever side has room; on narrow screens below
    // it, or above.
    const list = element.parentNode.getBoundingClientRect();
    const { offsetWidth: width, offsetHeight: height } = docs;
    const clampTop = (top) => Math.max(8, Math.min(top, window.innerHeight - height - 8));
    if (list.right + 4 + width <= window.innerWidth - 8) {
      docs.style.left = `${list.right + 4}px`;
      docs.style.top = `${clampTop(list.top)}px`;
    } else if (list.left - 4 - width >= 8) {
      docs.style.left = `${list.left - 4 - width}px`;
      docs.style.top = `${clampTop(list.top)}px`;
    } else {
      docs.style.left = `${Math.max(8, Math.min(list.left, window.innerWidth - width - 8))}px`;
      docs.style.top = `${list.bottom + 4 + height <= window.innerHeight - 8 ? list.bottom + 4 : Math.max(8, list.top - 4 - height)}px`;
    }
  };

  // The completion itself, then any import the server says it needs, from
  // the bottom up so earlier positions stay valid.
  const pick = (cm, data, completion) => {
    const { item } = completion;
    const at = ({ line, character }) => CodeMirror.Pos(line, character);
    cm.operation(() => {
      cm.replaceRange(item.text, data.from, data.to, "complete");
      [...item.edits]
        .sort((a, b) => b.range.start.line - a.range.start.line || b.range.start.character - a.range.start.character)
        .forEach((edit) => cm.replaceRange(edit.newText, at(edit.range.start), at(edit.range.end), "complete"));
    });
  };

  const hint = (cm, callback) => {
    const cursor = cm.getCursor();
    const line = cm.getLine(cursor.line);
    let start = cursor.ch;
    while (start > 0 && NAME.test(line[start - 1])) start -= 1;
    const prefix = line.slice(start, cursor.ch).toLowerCase();
    complete(cursor.line, cursor.ch).then((items) => {
      const list = items
        .filter((item) => item.filter.toLowerCase().startsWith(prefix))
        .sort((a, b) => a.sort.localeCompare(b.sort))
        .slice(0, LIMIT)
        .map((item) => ({
          text: item.text,
          item,
          hint: pick,
          render(element) {
            element.innerHTML = `<span class="ellie-hint-label"></span><span class="ellie-hint-detail"></span>`;
            element.firstChild.textContent = item.label;
            // The type, without "name :" in front.
            element.lastChild.textContent = item.signature?.replace(/^[^:]*?\s:\s/, "") ?? "";
          },
        }));
      if (!list.length) return callback(null);
      const data = { list, from: CodeMirror.Pos(cursor.line, start), to: cursor };
      CodeMirror.on(data, "select", (completion, element) => showDocs(completion.item, element));
      CodeMirror.on(data, "close", hideDocs);
      // Typing on replaces the list, and once nothing matches there is no next
      // one to select from or to close.
      CodeMirror.on(data, "update", hideDocs);
      callback(data);
    });
  };
  hint.async = true;

  const open = () =>
    cm.showHint({
      hint,
      completeSingle: false,
      // Typing any of these ends the name being completed.
      closeCharacters: /[\s()[\]{};:>,=|\\"+\-*/<]/,
    });

  let timer = null;
  cm.on("inputRead", (_cm, change) => {
    if (cm.state.completionActive) return;
    const typed = change.text.join("\n").slice(-1);
    if (!NAME.test(typed) && typed !== ".") return;
    // Elm mode marks a string still being typed as an error.
    const token = cm.getTokenAt(cm.getCursor());
    if (/string|comment/.test(token.type ?? "") || (token.type === "error" && /^["']/.test(token.string))) return;
    clearTimeout(timer);
    timer = setTimeout(open, 50);
  });
  cm.addKeyMap({ "Ctrl-Space": open });
}
