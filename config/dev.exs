import Config

# Configure your database
config :ellie, Ellie.Repo,
  database: Path.expand("../ellie_dev.db", __DIR__),
  pool_size: 5,
  stacktrace: true,
  show_sensitive_data_on_connection_error: true

# For development, we disable any cache and enable
# debugging and code reloading.
#
# The watchers configuration can be used to run external
# watchers to your application. For example, we can use it
# to bundle .js and .css sources.
config :ellie, EllieWeb.Endpoint,
  # Binding to loopback ipv4 address prevents access from other machines.
  # Change to `ip: {0, 0, 0, 0}` to allow access from other machines.
  http: [ip: {127, 0, 0, 1}],
  check_origin: false,
  code_reloader: true,
  debug_errors: true,
  secret_key_base: "zgFFLZkRIvaqa89vv8UQ3z/8fSQC5Ye3a4GNTAJD0Zt2aJXfZZU7KRfG4Phfn/vT",
  # Vite serves the app on :8080 and proxies /api here (assets/vite.config.js).
  watchers: [
    {Path.expand("../assets/dev-server.sh", __DIR__), [cd: Path.expand("../assets", __DIR__)]}
  ]

# Do not include metadata nor timestamps in development logs
config :logger, :default_formatter, format: "[$level] $message\n"

# Set a higher stacktrace during development. Avoid configuring such
# in production as building large stacktraces may be expensive.
config :phoenix, :stacktrace_depth, 20

# Initialize plugs at runtime for faster development compilation
config :phoenix, :plug_init_mode, :runtime
