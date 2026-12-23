defmodule Ellie.Packages.Downloader do
  @moduledoc """
  Downloads the packages `Ellie.Packages` doesn't have yet, checks them the way
  elm does, and stores them.

  Several of these run side by side, and requests for the same version always
  go to the same one. That limits how much is downloaded at once, and a version
  many people ask for together is downloaded once.
  """
  use GenServer

  alias Ellie.{Packages, PackageSite}
  alias Ellie.Packages.Archive

  def child_spec(_opts) do
    PartitionSupervisor.child_spec(
      name: __MODULE__,
      partitions: 8,
      child_spec: %{id: __MODULE__, start: {GenServer, :start_link, [__MODULE__, nil]}}
    )
  end

  @spec get(String.t(), String.t()) ::
          {:ok, binary()} | {:error, :not_found | :gone | :unavailable}
  def get(name, version) do
    package = {name, version}
    GenServer.call({:via, PartitionSupervisor, {__MODULE__, package}}, package, 30_000)
  catch
    # Not done in time, which leaves it to finish for the next request, or crashed.
    :exit, _ -> {:error, :unavailable}
  end

  @impl true
  def init(nil), do: {:ok, nil}

  @impl true
  def handle_call({name, version}, _from, nil) do
    case Packages.stored(name, version) || download(name, version) do
      {:error, _} = error -> {:reply, error, nil}
      packed -> {:reply, {:ok, packed}, nil}
    end
  end

  defp download(name, version) do
    with :ok <- listed(name, version),
         {:ok, zip, hash} <- PackageSite.zip(name, version),
         true <- sha1(zip) == hash || {:error, :gone} do
      packed = zip |> Archive.files() |> Archive.pack()
      :ok = Packages.store(name, version, packed)
      packed
    end
  end

  defp sha1(data), do: :crypto.hash(:sha, data) |> Base.encode16(case: :lower)

  # Keeps made-up names from reaching package.elm-lang.org.
  defp listed(name, version) do
    case PackageSite.versions() do
      {:ok, body} ->
        if version in Map.get(Jason.decode!(body), name, []), do: :ok, else: {:error, :not_found}

      :error ->
        {:error, :unavailable}
    end
  end
end
