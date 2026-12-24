# The frontend, then the Mix release that serves it. The versions of Node, Elm,
# Elixir and Erlang are the ones in mise.toml.
FROM node:26.12.1-trixie-slim AS frontend

# Elm downloads the packages in elm.json, over HTTPS.
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates
RUN npm install --global elm@0.19.3-0

WORKDIR /app/assets
COPY assets/package.json assets/package-lock.json ./
RUN npm ci

COPY assets ./
# For the page at /licenses.
COPY LICENSE.md ../
COPY wasm/notices.mjs ../wasm/
RUN npm run build

FROM hexpm/elixir:1.20.4-erlang-29.1.2-debian-trixie-20261027-slim AS build

RUN apt-get update && apt-get install -y --no-install-recommends build-essential ca-certificates git

WORKDIR /app
ENV MIX_ENV=prod
RUN mix local.hex --force && mix local.rebar --force

# Dependencies only build again when one of these changes.
COPY mix.exs mix.lock ./
RUN mix deps.get --only prod
COPY config/config.exs config/prod.exs config/
RUN mix deps.compile

COPY lib lib
COPY priv priv
COPY --from=frontend /app/priv/static priv/static
COPY config/runtime.exs config/
RUN mix release

FROM debian:trixie-20261027-slim

RUN apt-get update \
  && apt-get install -y --no-install-recommends ca-certificates libncurses6 libstdc++6 openssl \
  && rm -rf /var/lib/apt/lists/*

COPY --from=litestream/litestream:0.5.21 /usr/local/bin/litestream /usr/local/bin/
COPY litestream.yml /etc/

ENV LANG=C.UTF-8 PHX_SERVER=true
COPY --from=build /app/_build/prod/rel/ellie /app

# litestream.yml says to start Ellie. On a new, empty volume the database comes
# back from the bucket first.
CMD litestream restore -if-db-not-exists -if-replica-exists "$DATABASE_PATH" && exec litestream replicate
