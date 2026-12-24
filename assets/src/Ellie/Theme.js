// Puts the Catppuccin flavor class from @catppuccin/tailwindcss on <html>.
// Reads the appearance Ellie.Settings saves:
//   { mode: "system", dark } | { mode: "light" } | { mode: "dark", dark }
// Light is always Latte. "system" follows the OS preference and keeps
// following it while the page is open.
const DARK_FLAVORS = ["frappe", "macchiato", "mocha"];
const FLAVORS = ["latte", ...DARK_FLAVORS];
const prefersDark = window.matchMedia("(prefers-color-scheme: dark)");

let appearance = {};

const flavor = ({ mode = "system", dark }) => {
  const isDark = mode === "dark" || (mode === "system" && prefersDark.matches);
  if (!isDark) return "latte";
  return DARK_FLAVORS.includes(dark) ? dark : "mocha";
};

const apply = () => {
  const root = document.documentElement;
  const next = flavor(appearance);
  if (root.classList.contains(next)) return;
  root.classList.remove(...FLAVORS);
  root.classList.add(next);
  // The installed app's title bar goes on from the navbar below it.
  document
    .querySelector('meta[name="theme-color"]')
    ?.setAttribute("content", getComputedStyle(root).getPropertyValue("--catppuccin-color-mantle"));
};

const follow = (settings) => {
  appearance = settings?.appearance ?? {};
  apply();
  prefersDark.addEventListener("change", apply);
};

export default {
  // The editor: follows the settings as they change too.
  start(app, settings) {
    follow(settings);
    app.ports.saveSettings.subscribe((saved) => {
      appearance = saved.appearance;
      apply();
    });
  },
  // Pages that only read the settings (the embed).
  follow,
};
