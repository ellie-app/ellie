// Bridges Ellie.Zip's port: downloads the project, laid out as the compiler
// sees it (Compiler/worker.js), so this builds and runs it:
//
//   elm make src/Main.elm --output=elm.js, then open index.html
import { strToU8, zipSync } from "fflate";

// What a page starts with, up to where its <head> begins, with the doctype as
// a group. Quoted attribute values may contain ">", and <header> isn't <head>.
const attributes = `(?:"[^"]*"|'[^']*'|[^>"'])*`;
const OPENING = new RegExp(
  `^(\\s*<!doctype${attributes}>)?(?:\\s*<html(?=[\\s>])${attributes}>)?(?:\\s*<head(?=[\\s>])${attributes}>)?`,
  "i",
);

// Ellie runs the page in standards mode, as UTF-8, with the program in its
// <head> (buildDocument in Ui/Output.js). On its own the page has to say so
// itself, and load elm.js. The rest of it stays as written.
const standalone = (html) => {
  const [opening, doctype] = html.match(OPENING);
  const content = html.slice(opening.length).replace(/^\s*\n/, "");
  const [indent] = content.match(/^[ \t]*/);
  return [
    ...(doctype ? [] : ["<!doctype html>"]),
    ...(opening ? [opening.trim()] : []),
    ...(/<meta\s[^>]*charset\s*=\s*["']?utf-8/i.test(html) ? [] : [`${indent}<meta charset="utf-8">`]),
    `${indent}<script src="elm.js"></script>`,
    content,
  ].join("\n");
};

export default {
  start(app) {
    app.ports.downloadZip.subscribe(({ name, elmJson, elm, html }) => {
      const zip = zipSync({
        // Indented like the ones elm writes.
        "elm.json": strToU8(`${JSON.stringify(JSON.parse(elmJson), null, 4)}\n`),
        "index.html": strToU8(standalone(html)),
        src: { "Main.elm": strToU8(elm) },
      });
      const link = document.createElement("a");
      link.href = URL.createObjectURL(new Blob([zip], { type: "application/zip" }));
      link.download = `${name}.zip`;
      link.click();
      // Not right away: iOS asks before it downloads.
      setTimeout(() => URL.revokeObjectURL(link.href), 60_000);
    });
  },
};
