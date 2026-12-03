defmodule Ellie.Release do
  @moduledoc """
  Tasks run from a release, where Mix is not available:

      bin/ellie eval "Ellie.Release.migrate()"
      bin/ellie eval "Ellie.Release.binstall()"
  """
  @app :ellie

  def migrate() do
    load_app()

    for repo <- Application.fetch_env!(@app, :ecto_repos) do
      {:ok, _, _} = Ecto.Migrator.with_repo(repo, &Ecto.Migrator.run(&1, :up, all: true))
    end
  end

  def binstall() do
    load_app()
    Elm.Platform.Binaries.install()
  end

  defp load_app() do
    Application.ensure_all_started(:ssl)
    Application.ensure_all_started(:req)
    Application.ensure_loaded(@app)
  end
end
