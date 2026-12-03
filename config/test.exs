import Config

# We don't run a server during test. If one is required,
# you can enable the server option below.
config :ellie, EllieWeb.Endpoint,
  http: [port: 4001],
  server: false

# Print only warnings and errors during test
config :logger, level: :warning

# Configure your database
config :ellie, Ellie.Repo,
  username: "postgres",
  password: "postgres",
  database: "ellie_test",
  hostname: "localhost",
  pool: Ecto.Adapters.SQL.Sandbox
