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

  @doc """
  Whether this is the zip with this SHA-1, or was when `package`
  (`"elm/json"`) was published.

  GitHub names the zip's folder after the account and the repository. Renaming
  either changes the hash of every zip there is, and elm refuses the package
  from then on. With the folder's old name back in, the zip is the published
  one again.
  """
  @spec published?(binary(), String.t(), String.t()) :: boolean()
  def published?(zip, hash, package) do
    sha1(zip) == hash or sha1(rename_folder(zip, String.replace(package, "/", "-"))) == hash
  end

  defp sha1(data), do: :crypto.hash(:sha, data) |> Base.encode16(case: :lower)

  # Names aren't compressed. Changing them moves everything after the first one,
  # and the directory at the zip's end says where each file starts.
  defp rename_folder(zip, name) do
    {end_at, _} = zip |> :binary.matches("PK\x05\x06") |> List.last()

    <<_::binary-size(^end_at), counts::binary-12, size::little-32, start::little-32,
      comment::binary>> = zip

    entries = entries(binary_part(zip, start, size))
    [%{name: first} | _] = entries
    [folder | _] = String.split(first, "/")
    renamed = "#{name}-#{folder |> String.split("-") |> List.last()}"
    longer = byte_size(renamed) - byte_size(folder)

    rename = fn name -> [renamed, binary_slice(name, byte_size(folder)..-1//1)] end
    ends = Enum.map(tl(entries), & &1.offset) ++ [start]
    moved = length(entries) * longer

    files =
      Enum.zip_with(entries, ends, fn %{name: name, offset: offset}, file_end ->
        <<head::binary-26, name_size::little-16, extra::binary-2, _name::binary-size(name_size),
          rest::binary>> =
          binary_part(zip, offset, file_end - offset)

        [head, <<name_size + longer::little-16>>, extra, rename.(name), rest]
      end)

    directory =
      Enum.with_index(entries, fn entry, index ->
        [
          entry.head,
          <<byte_size(entry.name) + longer::little-16>>,
          entry.sizes,
          <<entry.offset + index * longer::little-32>>,
          rename.(entry.name),
          entry.rest
        ]
      end)

    [
      files,
      directory,
      counts,
      <<size + moved::little-32, start + moved::little-32>>,
      comment
    ]
  end

  defp entries(<<>>), do: []

  defp entries(
         <<head::binary-28, name_size::little-16, extra::little-16, comment::little-16,
           other::binary-8, offset::little-32, name::binary-size(name_size),
           rest::binary-size(extra + comment), entries::binary>>
       ) do
    entry = %{
      head: head,
      name: name,
      sizes: <<extra::little-16, comment::little-16, other::binary>>,
      offset: offset,
      rest: rest
    }

    [entry | entries(entries)]
  end
end
