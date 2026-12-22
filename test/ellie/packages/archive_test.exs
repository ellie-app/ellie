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

  test "knows a published zip, also after its account or repository was renamed" do
    published = package_zip("elm-json-f8a2b3c", @files)
    hash = sha1(published)

    assert Archive.published?(published, hash, "elm/json")

    for folder <- ["some-one-json-f8a2b3c", "elm-js-f8a2b3c", "e-j-f8a2b3c"] do
      assert Archive.published?(package_zip(folder, @files), hash, "elm/json")
    end
  end

  test "doesn't take a zip with anything else changed" do
    hash = sha1(package_zip("elm-json-f8a2b3c", @files))
    changed = List.keyreplace(@files, "LICENSE", 0, {"LICENSE", "MIT"})

    refute Archive.published?(package_zip("elm-json-f8a2b3c", changed), hash, "elm/json")
    refute Archive.published?(package_zip("some-one-json-f8a2b3c", changed), hash, "elm/json")
    refute Archive.published?(package_zip("elm-json-0000000", @files), hash, "elm/json")
  end
end
