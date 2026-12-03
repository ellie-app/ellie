import Config

# Runtime configuration is executed for all environments, including
# releases, after compilation and before the system starts. Production
# reads everything it needs from environment variables.
if config_env() == :prod do
  fetch_env! = fn name ->
    System.get_env(name) ||
      raise "environment variable #{name} is missing"
  end

  host = fetch_env!.("PHX_HOST")

  static_url =
    case System.get_env("CDN_HOST") do
      nil -> [host: host, port: 443, scheme: "https"]
      cdn_host -> [host: cdn_host, port: 443, scheme: "https"]
    end

  config :ellie, EllieWeb.Endpoint,
    http: [ip: {0, 0, 0, 0, 0, 0, 0, 0}, port: String.to_integer(System.get_env("PORT", "4000"))],
    url: [host: host, port: 443, scheme: "https"],
    static_url: static_url,
    check_origin: ["https://" <> host],
    secret_key_base: fetch_env!.("SECRET_KEY_BASE")

  config :ellie, Ellie.Repo,
    url: fetch_env!.("DATABASE_URL"),
    ssl: System.get_env("DATABASE_SSL", "true") == "true",
    pool_size: String.to_integer(System.get_env("POOL_SIZE", "5"))

  config :sentry, dsn: System.get_env("SENTRY_DSN")
end
