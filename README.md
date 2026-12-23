# Ellie

The Elm playground. Code compiles and formats in the browser; a small Phoenix + SQLite backend saves and loads revisions, and keeps the Elm packages they use.

- `lib/`: the backend.
- `assets/`: the frontend, two Elm apps built with Vite: the editor (`src/App`) and the embed (`src/Embed`).
- `wasm/`: builds what the browser compiles with: elm and elm-format as WebAssembly, and the packages Ellie ships with.

## Setup

Tool versions are in `mise.toml`.

```sh
mise install
mix setup    # dependencies and database
```

## Development

```sh
iex -S mix phx.server
```

Open http://localhost:8080. Vite serves the frontend there and passes API requests on to Phoenix, on :4000.

`mix precommit` checks for warnings, formats and runs the backend's tests.

## Production

`mix assets.build` puts the frontend in `priv/static`, with brotli and gzip copies that Phoenix serves; then build a Mix release. It needs `DATABASE_PATH`, `SECRET_KEY_BASE` and `PHX_HOST`, and serves requests when `PHX_SERVER=true`.

`mix deploy` does both and puts the result on [Fly](https://fly.io), at https://ellie-app.com. The frontend is built on your machine, the release from the `Dockerfile` on Fly's. The app runs on one machine, with the database on its volume; `fly.toml` has the settings. You need `flyctl`, signed in with `fly auth login`.

[Litestream](https://litestream.io) copies the database to a bucket as it changes (`litestream.yml`). Make the bucket with `fly storage create` before the first deploy: Ellie doesn't start without one. A machine with an empty volume gets the last copy back when it starts. To get a copy from any time in the last week next to the live database:

```sh
fly ssh console -C "litestream restore -timestamp 2027-01-31T12:00:00Z -o /tmp/ellie.db /data/ellie.db"
```

## The in-browser compiler

`mix wasm.build` writes three files to `assets/compiler`. They're in git, so you only need it to change them. Name one to build only that, as in `mix wasm.build packages`.

| Target | File | |
|---|---|---|
| `elm` | `elm.wasm` | elm 0.19.3, cut down to `elm make` |
| `elm-format` | `elm-format.wasm` | elm-format 0.8.8 |
| `packages` | `home.bin` | the packages in `wasm/packages/elm.json`, compiled |

The first two are Haskell, built from upstream's source with the patches in `wasm/`. They need autoconf and a GHC that targets wasm; the install command is at the top of `wasm/build.sh`.

Each file has a `.LICENSE` next to it, for everything in it. The page at `/licenses` shows those with the licenses of what `assets/` uses.

`mix wasm.test` runs the app's own workers and fails if they compile, report an error or format differently from native elm and elm-format. It also tests how Ellie picks package versions.

The packages Ellie ships with are compiled already. A project's other packages come from the backend, which gets each version from GitHub once and keeps it, and are compiled in the browser with the project. A saved project keeps the versions of all its packages, even when Ellie ships newer ones. To ship another package or a newer version, change `wasm/packages/elm.json` and build `packages`. New projects start with the versions in `assets/src/Ellie/Draft.elm`, so those have to be among them.
