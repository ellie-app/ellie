defmodule Ellie do
  use Application

  def start(_type, _args) do
    children = [
      Elm,
      Ellie.Repo,
      {Phoenix.PubSub, name: Ellie.PubSub},
      EllieWeb.Endpoint,
      {Absinthe.Subscription, EllieWeb.Endpoint},
      Ellie.Adapters.Embed.Local,
      Ellie.Adapters.Workspace.Local,
      EllieWeb.Scheduler,
      {Task, &Ellie.Domain.Search.reload/0}
    ]

    :logger.add_handler(:sentry_handler, Sentry.LoggerHandler, %{})

    opts = [strategy: :one_for_one, name: Ellie.Supervisor]
    Supervisor.start_link(children, opts)
  end

  def config_change(changed, _new, removed) do
    EllieWeb.Endpoint.config_change(changed, removed)
    :ok
  end
end
