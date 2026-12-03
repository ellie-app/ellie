defmodule Elm do
  use Supervisor

  def start_link(_opts \\ []) do
    Supervisor.start_link(__MODULE__, :ok, name: __MODULE__)
  end

  @impl Supervisor
  def init(:ok) do
    Supervisor.init([Elm.Platform.Local18], strategy: :one_for_one)
  end
end
