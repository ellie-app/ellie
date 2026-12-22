defmodule Ellie.Packages do
  @moduledoc """
  The Elm packages projects are compiled with, kept for good once someone has
  asked for them. Repositories disappear from GitHub, and elm can't install
  their packages after that. A published version never changes.
  """

  alias Ellie.Packages.{Downloader, Package}
  alias Ellie.Repo

  @doc """
  The files of a package version, packed by `Ellie.Packages.Archive.pack/1`.

  Errors: `:not_found` when Elm 0.19 has no such version, `:gone` when it was
  published but GitHub no longer has it as it was, and `:unavailable` when
  downloading failed for now.
  """
  @spec get(String.t(), String.t()) ::
          {:ok, binary()} | {:error, :not_found | :gone | :unavailable}
  def get(name, version) do
    case stored(name, version) do
      nil -> Downloader.get(name, version)
      files -> {:ok, files}
    end
  end

  @doc "The files if they're here already, or nil."
  @spec stored(String.t(), String.t()) :: binary() | nil
  def stored(name, version) do
    case Repo.get_by(Package, name: name, version: version) do
      nil -> nil
      package -> package.files
    end
  end

  @spec store(String.t(), String.t(), binary()) :: :ok
  def store(name, version, files) do
    Repo.insert!(%Package{name: name, version: version, files: files})
    :ok
  end
end
