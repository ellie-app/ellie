# Ellie

## Development

Ellie is a web application with an Elixir backend and an Elm frontend.
For development we rely on the Mix and Phoenix development cycle tasks.
The development environment requires the versions pinned in `.tool-versions`
(works with [mise](https://mise.jdx.dev) or asdf):

- [Erlang/OTP](https://www.erlang.org) 29 and [Elixir](https://elixir-lang.org/install.html) 1.20
- [PostgreSQL](https://www.postgresql.org/) 15 or newer, with the `pg_trgm` extension available
- [Node](https://nodejs.org) 24

The dev config connects to `postgres:postgres@localhost:5432`. Provided that server is running, set up and then start
the dev server with:

```sh
$ make bootstrap
$ make serve
```

`make bootstrap` downloads the Elm compiler and elm-format binaries for your platform into `priv/bin`
(`mix ellie.binstall`). The Elm 0.18 binaries are x86-64 only and run under Rosetta on Apple Silicon.

## Production

`make release` builds a Mix release tarball (`ellie.tar.gz`). The release reads its configuration from the environment
(see `config/runtime.exs`):

| Variable          | Required | Purpose                                                    |
| ----------------- | -------- | ---------------------------------------------------------- |
| `PHX_HOST`        | yes      | Public host name, e.g. `ellie-app.com`                     |
| `SECRET_KEY_BASE` | yes      | Signs workspace tokens; must stay stable across deploys    |
| `DATABASE_URL`    | yes      | Postgres connection URL                                    |
| `DATABASE_SSL`    | no       | `true` (default) or `false`                                |
| `POOL_SIZE`       | no       | Database pool size, default `5`                            |
| `PORT`            | no       | HTTP port, default `4000`                                  |
| `CDN_HOST`        | no       | Host serving `/assets`, defaults to `PHX_HOST`             |
| `SENTRY_DSN`      | no       | Enables error reporting                                    |

Release commands:

```sh
$ bin/binstall   # download the Elm binaries for the host platform
$ bin/migrate    # run database migrations
$ bin/ellie start
```

On Linux hosts, install [libsysconfcpus](https://github.com/obmarg/libsysconfcpus) so the Elm compiler runs as if the
machine had a single CPU; it is used automatically when `sysconfcpus` is on the `PATH`.

The AWS CloudFormation templates and CodeDeploy scripts in `templates/` and `scripts/` predate the move to Mix releases
and are being replaced; see `docs/cloudflare-migration.md`.
