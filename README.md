# Ellie

[Ellie](https://ellie-app.com) is an [Elm](https://elm-lang.org) editor in the browser. Write a program, run it, and share it with a link or an embed.

Programs compile on your own device, with Elm's compiler built to WebAssembly. The server only saves projects and downloads the packages they use.

## Run it locally

[mise](https://mise.jdx.dev) installs the tools, in the versions `mise.toml` asks for.

```sh
mise install
mix setup
iex -S mix phx.server
```

Then open http://localhost:8080.

- `assets/` is the frontend: the editor (`src/App`) and the embed (`src/Embed`), written in Elm and built with Vite.
- `lib/` is the server, written in Elixir with Phoenix. It keeps everything in one SQLite database.
- `wasm/` builds the compiler, elm-format and the packages Ellie ships with.

`mix precommit` checks for warnings, formats the server's code and runs its tests.

## Deploy

Every push to `main` goes live on [Fly](https://fly.io), built with the `Dockerfile` and set up as in `fly.toml`. To deploy from your machine, run `fly deploy`.

The database is on the disk of the app's only machine. [Litestream](https://litestream.io) copies it to a bucket as it changes, and brings it back when a machine starts without one. This puts a copy from any time in the last week next to the live database:

```sh
fly ssh console -C "litestream restore -timestamp 2027-01-31T12:00:00Z -o /tmp/ellie.db /data/ellie.db"
```

For an Ellie of your own, change the app's name and `PHX_HOST` in `fly.toml`. Before the first deploy, run `fly apps create` and `fly storage create`, and set `SECRET_KEY_BASE` with `fly secrets set`.

## Change the compiler or the packages

Their builds are in git, in `assets/compiler`. `wasm/build.sh` says what you need to make new ones.

```sh
mix wasm.build    # everything, or name one: mix wasm.build packages
mix wasm.test     # compares the results with the real elm and elm-format
```

To ship another package or a newer version, change `wasm/packages/elm.json` and build `packages`. The versions new projects start with, in `assets/src/Ellie/Draft.elm`, have to be among them.
