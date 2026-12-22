// The card shown while the mouse rests on a name in an Elm editor: its type,
// its documentation and a link to package.elm-lang.org, from the language
// server. Pointer devices only; on touch screens the symbol bar under the
// editor does this job.
import { highlight as highlightElm } from "./highlight.js";
import { renderMarkdown } from "./markdown.js";

const DELAY = 300;

export function attachHover(cm, { CodeMirror, describe }) {
  let timer = null;
  let shown = null; // { from, to } of the name the card is for
  let request = 0;
  const card = document.createElement("div");
  card.className =
    "ellie-hover cm-s-catppuccin fixed z-50 hidden max-h-80 max-w-xl overflow-auto overscroll-contain rounded-md bg-ctp-mantle text-sm text-ctp-text shadow-lg outline-1 outline-ctp-surface1";
  document.body.appendChild(card);

  const highlight = (code) => highlightElm(CodeMirror, code);

  const hide = () => {
    clearTimeout(timer);
    request += 1;
    shown = null;
    card.classList.add("hidden");
  };

  const show = async (word) => {
    if (shown && shown.from.line === word.anchor.line && shown.from.ch === word.anchor.ch) return;
    const mine = ++request;
    const symbol = await describe(word.anchor.line, word.anchor.ch);
    if (mine !== request) return;
    if (!symbol) return hide();
    shown = { from: word.anchor };
    card.innerHTML =
      `<pre class="px-3 py-2 whitespace-pre-wrap">${highlight(symbol.signature)}</pre>` +
      (symbol.docs
        ? `<div class="ellie-hover-docs border-t border-ctp-surface0 px-3 py-2">${renderMarkdown(symbol.docs, { base: symbol.docsBase, highlight })}</div>`
        : "") +
      (symbol.link
        ? `<a class="block border-t border-ctp-surface0 px-3 py-1.5 text-xs text-ctp-mauve hover:underline" href="${symbol.link.url}" target="_blank" rel="noopener">${symbol.link.label} on package.elm-lang.org ↗</a>`
        : "");
    // Below the name, or above it when there is more room there.
    const at = cm.charCoords(word.anchor, "window");
    card.classList.remove("hidden");
    card.style.left = `${Math.max(8, Math.min(at.left, window.innerWidth - card.offsetWidth - 8))}px`;
    const below = window.innerHeight - at.bottom;
    card.style.top = below >= card.offsetHeight + 8 || below > at.top ? `${at.bottom + 4}px` : `${at.top - card.offsetHeight - 4}px`;
  };

  // coordsChar gives the nearest boundary between characters, so the word
  // there may start or end at it: check the words on both sides against the
  // mouse.
  const wordUnder = (x, y) => {
    const pos = cm.coordsChar({ left: x, top: y }, "window");
    for (const ch of [pos.ch, pos.ch - 1]) {
      if (ch < 0) continue;
      const word = cm.findWordAt({ line: pos.line, ch });
      const start = cm.charCoords(word.anchor, "window");
      const end = cm.charCoords(word.head, "window");
      const isName = /^[\w']+$/.test(cm.getRange(word.anchor, word.head));
      if (isName && x >= start.left && x <= end.left && y >= start.top && y <= start.bottom) return word;
    }
    return null;
  };

  const lines = cm.getWrapperElement().querySelector(".CodeMirror-lines");
  lines.addEventListener("mousemove", (event) => {
    clearTimeout(timer);
    const word = wordUnder(event.clientX, event.clientY);
    if (!word) {
      if (shown) timer = setTimeout(hide, DELAY);
      return;
    }
    timer = setTimeout(() => show(word), DELAY);
  });
  // Leaving for the card (to follow its link or select text) keeps it open.
  lines.addEventListener("mouseleave", (event) => {
    clearTimeout(timer);
    if (!card.contains(event.relatedTarget)) timer = setTimeout(hide, DELAY);
  });
  card.addEventListener("mouseenter", () => clearTimeout(timer));
  card.addEventListener("mouseleave", () => (timer = setTimeout(hide, DELAY)));
  cm.on("keydown", hide);
  cm.on("scroll", hide);
  cm.on("blur", (_cm, event) => event?.relatedTarget && !card.contains(event.relatedTarget) && hide());

  return { destroy: () => (hide(), card.remove()) };
}
