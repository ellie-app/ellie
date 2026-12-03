import { fileURLToPath } from "node:url";
import { defineConfig } from "vite";
import elm from "vite-plugin-elm";

const resolve = path => fileURLToPath(new URL(path, import.meta.url));

// Placeholders in Ellie.Constants, replaced in the compiled Elm output. The
// HOSTNAME and PROTOCOL patterns include the string quotes so that the
// literal becomes a runtime expression.
const replacePlaceholders = mode => code =>
  code
    .replace(/'%HOSTNAME%'/g, "window.location.host")
    .replace(/'%PROTOCOL%'/g, "window.location.protocol")
    .replace(/%ENV%/g, mode)
    .replace(/%PACKAGE_SITE%/g, "https://package.elm-lang.org");

// Writes priv/static/manifest.json in the format Phoenix's
// `cache_static_manifest` reads, mapping each entry to its hashed file.
// Phoenix 1.8 requires a `digests` key; it only feeds `static_integrity`,
// which the templates do not use.
const phoenixManifest = () => ({
  name: "phoenix-manifest",
  generateBundle(_options, bundle) {
    const latest = {};
    for (const file of Object.values(bundle)) {
      if (file.type === "chunk" && file.isEntry) {
        latest[`assets/${file.name}.js`] = `assets/${file.fileName}`;
      }
    }
    this.emitFile({
      type: "asset",
      fileName: "manifest.json",
      source: JSON.stringify({ version: 1, latest, digests: {} }, null, 2)
    });
  }
});

// Phoenix runs the watch build as an endpoint watcher and expects it to exit
// once its stdin closes.
const exitWithStdin = () => ({
  name: "exit-with-stdin",
  configResolved(config) {
    if (!config.build.watch) return;
    process.stdin.on("end", () => process.exit(0));
    process.stdin.resume();
  }
});

export default defineConfig(({ mode }) => {
  const production = mode === "production";

  return {
    // Chunks and assets are resolved relative to the importing module, so the
    // bundles work from /assets/ as well as from a CDN origin set as
    // `static_url` in production.
    base: "./",
    plugins: [
      elm({
        debug: !production,
        optimize: production,
        postprocess: replacePlaceholders(mode)
      }),
      phoenixManifest(),
      exitWithStdin()
    ],
    build: {
      outDir: resolve("../priv/static"),
      emptyOutDir: true,
      sourcemap: !production,
      minify: production ? "terser" : false,
      terserOptions: {
        compress: {
          pure_funcs: [
            "F2",
            "F3",
            "F4",
            "F5",
            "F6",
            "F7",
            "F8",
            "F9",
            "A2",
            "A3",
            "A4",
            "A5",
            "A6",
            "A7",
            "A8",
            "A9"
          ],
          pure_getters: true,
          keep_fargs: false,
          unsafe_comps: true,
          unsafe: true
        },
        mangle: true
      },
      rolldownOptions: {
        input: {
          editor: resolve("src/Pages/Editor/index.js"),
          embed: resolve("src/Pages/Embed/index.js")
        },
        output: {
          entryFileNames: production ? "[name]-[hash].js" : "[name].js",
          chunkFileNames: "chunk.[name]-[hash].js",
          assetFileNames: "[name]-[hash][extname]"
        }
      }
    }
  };
});
