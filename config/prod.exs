import Config

config :logger, level: :info

config :ellie, EllieWeb.Endpoint,
  cache_static_manifest: "priv/static/manifest.json",
  server: true

# Runtime production configuration, including reading
# of environment variables, is done in config/runtime.exs.
