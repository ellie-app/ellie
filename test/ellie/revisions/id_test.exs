defmodule Ellie.Revisions.IdTest do
  use ExUnit.Case, async: true

  alias Ellie.Revisions.Id

  @alphabet String.graphemes("23456789bcdfghjkmnpqrstvwxyzBCDFGHJKLMNPQRSTVWXYZ")

  describe "generate/0" do
    test "makes 12 characters from the PrettyId alphabet, never ending in the legacy a1 suffix" do
      for _ <- 1..1_000 do
        id = Id.generate()
        assert String.length(id) == 12
        assert Enum.all?(String.graphemes(id), &(&1 in @alphabet))
        refute String.ends_with?(id, "a1")
        assert Id.valid?(id)
      end
    end

    test "doesn't repeat" do
      ids = for _ <- 1..10_000, do: Id.generate()
      assert length(Enum.uniq(ids)) == length(ids)
    end
  end

  describe "valid?/1" do
    test "accepts old IDs, with and without the a1 suffix" do
      assert Id.valid?("BLKmFsQHtXqa1")
      assert Id.valid?("3Fz8hKx")
    end

    test "rejects paths that aren't IDs" do
      for path <- [
            "",
            "a1",
            "api",
            "embed",
            "favicon.png",
            "robots.txt",
            "BLKm/FsQ",
            String.duplicate("b", 25)
          ] do
        refute Id.valid?(path), "expected #{inspect(path)} to be rejected"
      end
    end
  end
end
