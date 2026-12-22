// A .LICENSE file has a notice for everything in the file it sits next to: a
// name between two rules, then its license.
const rule = "=".repeat(80);

export const format = (notices) =>
  notices
    .map(({ name, text }) => `${rule}\n${name}\n${rule}\n\n${text.replaceAll("\r\n", "\n").replace(/^\s*\n/, "").trimEnd()}\n`)
    .join("\n");

export const parse = (file) => {
  const parts = file.split(new RegExp(`^${rule}\n(.+)\n${rule}\n\n`, "m")).slice(1);
  return parts.flatMap((name, i) => (i % 2 ? [] : [{ name, text: parts[i + 1].trimEnd() }]));
};
