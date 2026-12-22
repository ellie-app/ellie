// Fills in licenses.html, the page at /licenses: a notice for everything Ellie
// sends to browsers, which most of the licenses ask for.
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { parse } from "../wasm/notices.mjs";

const read = (file) => fs.readFileSync(path.join(import.meta.dirname, file), "utf8");

const licenseIn = (folder) => {
  const file = fs.readdirSync(folder).find((name) => /^(licen[cs]e|copying)/i.test(name));
  if (!file) throw new Error(`No license in ${folder}`);
  return fs.readFileSync(path.join(folder, file), "utf8");
};

// The packages in elm.json, where compiling the app has put them.
const elmPackages = () => {
  const { "elm-version": elm, dependencies } = JSON.parse(read("elm.json"));
  const home = path.join(process.env.ELM_HOME ?? path.join(os.homedir(), ".elm"), elm, "packages");
  return Object.entries({ ...dependencies.direct, ...dependencies.indirect }).map(([name, version]) => ({
    name: `${name} ${version}`,
    text: licenseIn(path.join(home, name, version)),
  }));
};

// Everything the JavaScript depends on, and the two that end up in the CSS.
const css = ["node_modules/tailwindcss", "node_modules/@catppuccin/tailwindcss"];
const npmPackages = () =>
  Object.entries(JSON.parse(read("package-lock.json")).packages)
    .filter(([folder, { dev, optional }]) => folder && ((!dev && !optional) || css.includes(folder)))
    .map(([folder, { version }]) => ({
      name: `${folder.split("node_modules/").at(-1)} ${version}`,
      text: licenseIn(path.join(import.meta.dirname, folder)),
    }));

const compiled = (name) => parse(read(`compiler/${name}.LICENSE`));

const sections = {
  ellie: () => [{ name: "Ellie", text: read("../LICENSE.md") }],
  compiler: () => [...compiled("elm"), ...compiled("elm-format")],
  elm: () => [...compiled("home"), ...elmPackages()],
  javascript: () => [...npmPackages(), { name: "Heroicons 2", text: read("src/Ellie/Ui/Icon.LICENSE") }],
};

const escape = (text) => text.replace(/[&<>]/g, (char) => `&#${char.charCodeAt(0)};`);

const view = ({ name, text }) => `
        <details class="border-t border-ctp-surface0">
          <summary class="cursor-pointer rounded-md py-2 text-sm font-medium hover:text-ctp-mauve focus-visible:outline-2 focus-visible:outline-ctp-mauve">${escape(name)}</summary>
          <pre class="pb-4 font-mono text-xs/5 wrap-anywhere whitespace-pre-wrap text-ctp-subtext0">${escape(text)}</pre>
        </details>`;

export default {
  name: "licenses",
  transformIndexHtml(html, { filename }) {
    if (path.basename(filename) !== "licenses.html") return;
    return html.replace(/<!-- (\w+) -->/g, (_, section) => {
      // Some packages are in more than one place.
      const notices = [...new Map(sections[section]().map((notice) => [notice.name, notice])).values()];
      return notices
        .sort((a, b) => a.name.localeCompare(b.name))
        .map(view)
        .join("");
    });
  },
};
