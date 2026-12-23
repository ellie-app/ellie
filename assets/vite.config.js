import fs from "node:fs/promises";
import path from "node:path";
import { promisify } from "node:util";
import zlib from "node:zlib";
import { defineConfig } from "vite";
import elm from "vite-plugin-elm";
import tailwindcss from "@tailwindcss/vite";
import licenses from "./vite.licenses.js";

// Dev: `iex -S mix phx.server` starts this server on :8080 (config/dev.exs),
// which serves the Elm apps and passes everything else Phoenix answers through
// to :4000. Build: `mix assets.build` writes priv/static, which Phoenix serves.

// As EllieWeb.AppController has them: / redirects to /new, and /embed and
// /embed/:id are embed.html.
const routes = {
  name: "routes",
  // Before Vite's own middlewares; returning a function would run it after.
  configureServer(server) {
    server.middlewares.use((req, res, next) => {
      const [path, query = ""] = req.url.split(/\?(.*)/s);
      if (path === "/") return res.writeHead(302, { location: "/new" }).end();
      if (/^\/embed(\/[^/]*)?\/?$/.test(path)) req.url = `/embed.html${query && "?" + query}`;
      next();
    });
  },
};

// Writes a .br and a .gz next to every file Phoenix serves compressed. The
// compiler goes from 15 MB to 2 MB, which takes brotli about 15 seconds.
const brotli = promisify(zlib.brotliCompress);
const gzip = promisify(zlib.gzip);
const precompress = {
  name: "precompress",
  apply: "build",
  async writeBundle({ dir }) {
    const files = (await fs.readdir(dir, { recursive: true })).filter((file) => /\.(js|css|svg|wasm|bin)$/.test(file));
    await Promise.all(
      files.map(async (name) => {
        const file = path.join(dir, name);
        const bytes = await fs.readFile(file);
        await Promise.all([
          brotli(bytes).then((packed) => fs.writeFile(`${file}.br`, packed)),
          gzip(bytes, { level: 9 }).then((packed) => fs.writeFile(`${file}.gz`, packed)),
        ]);
      }),
    );
  },
};

const phoenix = "http://127.0.0.1:4000";

export default defineConfig({
  // elm-language-server's shared code imports Node's path and perf_hooks; the
  // server ships a browser stand-in for perf_hooks.
  resolve: {
    alias: {
      path: "path-browserify",
      perf_hooks: "@elm-tooling/elm-language-server/out/browser/perf_hooks.js",
    },
  },
  // The language server worker loads part of itself with a dynamic import.
  worker: { format: "es" },
  // The app's own Elm debugger would sit on top of the editor; user programs
  // get theirs from the in-browser compiler instead.
  plugins: [elm({ debug: false }), tailwindcss(), routes, licenses, precompress],
  build: {
    outDir: "../priv/static",
    emptyOutDir: true,
    rollupOptions: { input: { main: "index.html", embed: "embed.html", terms: "terms.html", licenses: "licenses.html" } },
  },
  server: {
    strictPort: true,
    port: 8080,
    proxy: { "/api": phoenix, "/oembed": phoenix },
  },
});
