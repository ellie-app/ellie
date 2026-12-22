defmodule Ellie.Packages.Downloader do
  @moduledoc """
  Downloads the packages `Ellie.Packages` doesn't have yet, checks them the way
  elm does, and stores them.

  Several of these run side by side, and requests for the same version always
  go to the same one. That limits how much is downloaded at once, and a version
  many people ask for together is downloaded once.

  A version that can't be had is remembered for an hour, so asking for it again
  and again doesn't reach GitHub. It may come back after that.
  """
  use GenServer

  alias Ellie.{Packages, PackageSite}
  alias Ellie.Packages.Archive

  @forget_after :timer.hours(1)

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
  def init(nil), do: {:ok, %{}}

  @impl true
  def handle_call({name, version} = package, _from, missing) do
    now = System.monotonic_time(:millisecond)

    case missing do
      %{^package => {reason, since}} when now - since < @forget_after ->
        {:reply, {:error, reason}, missing}

      _ ->
        case Packages.stored(name, version) || download(name, version) do
          {:error, :unavailable} = error ->
            {:reply, error, missing}

          {:error, reason} = error ->
            {:reply, error, Map.put(missing, package, {reason, now})}

          packed ->
            {:reply, {:ok, packed}, missing}
        end
    end
  end

  defp download(name, version) do
    with :ok <- listed(name, version),
         {:ok, zip, hash} <- PackageSite.zip(name, version),
         true <- Archive.published?(zip, hash, name) || {:error, :gone},
         {:ok, files} <- with_elm_json(Archive.files(zip), name, version) do
      packed = Archive.pack(files)
      :ok = Packages.store(name, version, packed)
      packed
    end
  end

  # Elm reads it from package.elm-lang.org before it downloads the zip, so it
  # doesn't notice that a few zips have none, like 1602/json-schema 4.1.1's.
  defp with_elm_json(files, name, version) do
    if List.keymember?(files, "elm.json", 0) do
      {:ok, files}
    else
      with {:ok, elm_json} <- PackageSite.elm_json(name, version),
           do: {:ok, [{"elm.json", elm_json} | files]}
    end
  end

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
