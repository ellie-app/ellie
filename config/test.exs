import Config

# Configure your database
#
# The MIX_TEST_PARTITION environment variable can be used
# to provide built-in test partitioning in CI environment.
# Run `mix help test` for more information.
config :ellie, Ellie.Repo,
  database: Path.expand("../ellie_test.db", __DIR__),
  pool_size: 5,
  pool: Ecto.Adapters.SQL.Sandbox

# We don't run a server during test. If one is required,
# you can enable the server option below.
config :ellie, EllieWeb.Endpoint,
  http: [ip: {127, 0, 0, 1}, port: 4002],
  secret_key_base: "zcg8fdl/0zzi615X9yVt4YRUovDAyHQcaeU5cvZGlS9dWlaF0vci+Rt9WbXPODHy",
  server: false

# Print only warnings and errors during test
config :logger, level: :warning

# Initialize plugs at runtime for faster test compilation
config :phoenix, :plug_init_mode, :runtime

# package.elm-lang.org is stubbed with Req.Test.
config :ellie, :package_site_req_options, plug: {Req.Test, Ellie.PackageSite}
config :ellie, :package_site_ttl, 0

# Stand-ins for the HTML pages `vite build` writes to priv/static.
config :ellie, :app_pages_dir, Path.expand("../test/support/app_pages", __DIR__)

# Sort query params output of verified routes for robust url comparisons
config :phoenix,
  sort_verified_routes_query_params: true
