defmodule Ellie.Mixfile do
  use Mix.Project

  def project do
    [
      app: :ellie,
      version: "0.0.1",
      elixir: "~> 1.20",
      elixirc_paths: elixirc_paths(Mix.env()),
      start_permanent: Mix.env() == :prod,
      aliases: aliases(),
      deps: deps(),
      releases: releases(),
      listeners: [Phoenix.CodeReloader],
      default_task: "phx.server"
    ]
  end

  # Configuration for the OTP application.
  #
  # Type `mix help compile.app` for more information.
  def application do
    [
      mod: {Ellie, []},
      extra_applications: [:logger, :runtime_tools]
    ]
  end

  # Specifies which paths to compile per environment.
  defp elixirc_paths(:test), do: ["lib", "test/support"]
  defp elixirc_paths(_), do: ["lib"]

  # Specifies your project dependencies.
  #
  # Type `mix help deps` for examples and options.
  defp deps do
    [
      {:absinthe, "~> 1.12"},
      {:absinthe_plug, "~> 1.6"},
      {:absinthe_phoenix, "~> 2.1"},
      {:bandit, "~> 1.15"},
      {:ecto_sql, "~> 3.15"},
      {:jason, "~> 1.4"},
      {:murmur, "~> 2.0"},
      {:phoenix, "~> 1.8"},
      {:phoenix_ecto, "~> 4.7"},
      {:phoenix_html, "~> 4.4"},
      {:phoenix_live_reload, "~> 1.7", only: :dev},
      {:phoenix_view, "~> 2.0"},
      {:postgrex, "~> 0.23"},
      {:quantum, "~> 3.5"},
      {:req, "~> 0.7"},
      {:sentry, "~> 14.1"}
    ]
  end

  defp releases do
    [
      ellie: [
        include_executables_for: [:unix],
        steps: [:assemble, :tar]
      ]
    ]
  end

  # Aliases are shortcuts or tasks specific to the current project.
  # For example, to create, migrate and run the seeds file at once:
  #
  #     $ mix ecto.setup
  #
  # See the documentation for `Mix` for more info on aliases.
  defp aliases do
    [
      "ecto.setup": ["ecto.create", "ecto.migrate", "run priv/repo/seeds.exs"],
      "ecto.reset": ["ecto.drop", "ecto.setup"],
      test: ["ecto.create --quiet", "ecto.migrate --quiet", "test"],
      generate_schema: [
        "absinthe.schema.json --schema EllieWeb.Graphql.Schema ./priv/graphql/schema.json"
      ]
    ]
  end
end
