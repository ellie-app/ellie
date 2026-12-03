# This file is responsible for configuring your application
# and its dependencies with the aid of the Config module.
#
# This configuration file is loaded before any dependency and
# is restricted to this project.
import Config

# General application configuration
config :ellie,
  ecto_repos: [Ellie.Repo],
  env: config_env()

config :ellie, EllieWeb.Scheduler,
  jobs: [
    {"*/15 * * * *", {EllieWeb.Jobs.ReloadSearch, :run, []}},
    {"*/30 * * * *", {EllieWeb.Jobs.CleanupEmbeds, :run, []}},
    {"*/30 * * * *", {EllieWeb.Jobs.CleanupWorkspaces, :run, []}}
  ]

# Configures the endpoint
config :ellie, EllieWeb.Endpoint,
  adapter: Bandit.PhoenixAdapter,
  url: [host: "localhost", port: 4000],
  secret_key_base: "+ODF8PyQMpBDb5mxA117MqkLne/bGi0PZoTl5uIHAzck2hDAJ8uGJPzark0Aolyi",
  render_errors: [formats: [html: EllieWeb.ErrorView, json: EllieWeb.ErrorView], layout: false],
  pubsub_server: Ellie.PubSub

config :phoenix, :json_library, Jason

config :absinthe,
  schema: EllieWeb.Graphql.Schema

config :sentry,
  environment_name: config_env()

config :ellie, Ellie.Domain.Api,
  legacy_revisions_endpoint: "https://d10mybsezhhof0.cloudfront.net/revisions"

# Import environment specific config. This must remain at the bottom
# of this file so it overrides the configuration defined above.
import_config "#{config_env()}.exs"
