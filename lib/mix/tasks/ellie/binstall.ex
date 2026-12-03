defmodule Mix.Tasks.Ellie.Binstall do
  @shortdoc "Downloads the Elm compiler and elm-format binaries into priv/bin"
  use Mix.Task

  @requirements ["app.config"]

  @impl Mix.Task
  def run(_args) do
    Application.ensure_all_started(:req)
    Elm.Platform.Binaries.install()
  end
end
