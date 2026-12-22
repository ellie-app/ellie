# The Mix release, for fly.toml. The frontend isn't built here: `mix deploy`
# builds it first, into priv/static.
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
COPY config/runtime.exs config/
RUN mix release

FROM debian:trixie-20261027-slim

RUN apt-get update \
  && apt-get install -y --no-install-recommends ca-certificates libncurses6 libstdc++6 openssl \
  && rm -rf /var/lib/apt/lists/*

ENV LANG=C.UTF-8 PHX_SERVER=true
COPY --from=build /app/_build/prod/rel/ellie /app
CMD ["/app/bin/ellie", "start"]
