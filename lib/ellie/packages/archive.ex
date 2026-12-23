defmodule Ellie.Packages.Archive do
  @moduledoc """
  A package version's zip, as GitHub makes it from the version's tag: one
  folder, `elm-json-f8a2b3c/`, with the whole repository in it.
  """

  @doc "What compiling against the package takes, and its license, as `{path, bytes}`."
  @spec files(binary()) :: [{String.t(), binary()}]
  def files(zip) do
    {:ok, files} = :zip.unzip(zip, [:memory, file_filter: &needed?(elem(&1, 1))])
    for {name, bytes} <- files, do: {path(name), bytes}
  end

  @doc """
  The files as one, gzipped. It's laid out like home.bin
  (`wasm/packages/bundle.mjs`), with paths relative to the package:

      [u32 LE manifest length][manifest JSON: [{ path, size }]][bytes...]
  """
  @spec pack([{String.t(), binary()}]) :: binary()
  def pack(files) do
    manifest =
      Jason.encode!(for {path, bytes} <- files, do: %{path: path, size: byte_size(bytes)})

    :zlib.gzip([
      <<byte_size(manifest)::little-32>>,
      manifest | for({_path, bytes} <- files, do: bytes)
    ])
  end

  defp needed?(name),
    do: path(name) =~ ~r{\A(elm\.json|LICENSE|src/.+\.elm|src/Elm/Kernel/.+\.js)\z}

  defp path(name) do
    [_folder | path] = name |> List.to_string() |> String.split("/", parts: 2)
    Enum.join(path)
  end
end
