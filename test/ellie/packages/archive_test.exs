defmodule Ellie.Packages.ArchiveTest do
  use ExUnit.Case, async: true

  import Ellie.PackagesFixtures

  alias Ellie.Packages.Archive

  @files [
    {"elm.json", ~s({"type":"package"})},
    {"LICENSE", "BSD"},
    {"src/Json/Decode.elm", "module Json.Decode exposing (..)\n-- é\n"},
    {"src/Elm/Kernel/Json.js", "/* import */"}
  ]

  test "packs what compiling takes and the license, laid out like home.bin" do
    others = [
      {"README.md", "# json"},
      {"docs/LICENSE", "x"},
      {"examples/src/Main.elm", "x"},
      {"src/notes.txt", "x"},
      {"src/Other/Kernel/Json.js", "x"}
    ]

    <<length::little-32, manifest::binary-size(length), bytes::binary>> =
      package_zip("elm-json-f8a2b3c", @files ++ others)
      |> Archive.files()
      |> Archive.pack()
      |> :zlib.gunzip()

    assert Jason.decode!(manifest) ==
             for({path, bytes} <- @files, do: %{"path" => path, "size" => byte_size(bytes)})

    assert bytes == Enum.map_join(@files, &elem(&1, 1))
  end
end
