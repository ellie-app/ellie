defmodule Ellie.RevisionsTest do
  use Ellie.DataCase

  import Ellie.RevisionsFixtures

  alias Ellie.Revisions
  alias Ellie.Revisions.{Id, Revision}

  describe "create_revision/1" do
    test "saves the revision under a new ID that loads it back" do
      attrs = revision_attrs()
      assert {:ok, %Revision{id: id} = revision} = Revisions.create_revision(attrs)

      assert Id.valid?(id)
      assert revision.title == attrs["title"]
      assert revision.elm_code == attrs["elm_code"]
      assert revision.html_code == attrs["html_code"]
      assert revision.elm_json == attrs["elm_json"]
      assert %DateTime{} = revision.inserted_at

      assert Revisions.get_revision(id) == revision
    end

    test "gives every save its own ID, even of the same code" do
      assert revision_fixture().id != revision_fixture().id
    end

    test "keeps elm.json byte for byte" do
      pretty = Jason.encode!(Jason.decode!(elm_json()), pretty: true)
      assert revision_fixture(%{"elm_json" => pretty}).elm_json == pretty
    end

    test "allows an untitled project with no HTML" do
      revision = revision_fixture(%{"title" => "", "html_code" => ""})
      assert Revisions.get_revision(revision.id).title == ""
      assert Revisions.get_revision(revision.id).html_code == ""
    end

    test "defaults a missing title and HTML to empty" do
      attrs = Map.drop(revision_attrs(), ["title", "html_code"])
      assert {:ok, revision} = Revisions.create_revision(attrs)
      assert {revision.title, revision.html_code} == {"", ""}
    end

    test "requires Elm code and elm.json" do
      assert {:error, changeset} =
               Revisions.create_revision(revision_attrs(%{"elm_code" => "  ", "elm_json" => nil}))

      assert %{elm_code: ["can't be blank"], elm_json: ["can't be blank"]} = errors_on(changeset)
    end

    test "rejects a null title or HTML" do
      assert {:error, changeset} =
               Revisions.create_revision(revision_attrs(%{"title" => nil, "html_code" => nil}))

      assert %{title: ["can't be null"], html_code: ["can't be null"]} = errors_on(changeset)
    end

    test "rejects a title over 255 characters" do
      assert {:error, changeset} =
               Revisions.create_revision(revision_attrs(%{"title" => String.duplicate("x", 256)}))

      assert %{title: ["should be at most 255 character(s)"]} = errors_on(changeset)
    end

    test "rejects elm.json that isn't JSON" do
      assert {:error, changeset} = Revisions.create_revision(revision_attrs(%{"elm_json" => "{"}))
      assert %{elm_json: ["is not valid JSON"]} = errors_on(changeset)
    end

    test "rejects a package's elm.json and other JSON" do
      package =
        Jason.encode!(%{
          "type" => "package",
          "name" => "elm/core",
          "elm-version" => "0.19.0 <= v < 0.20.0"
        })

      for json <- [package, "[]", "\"elm.json\"", Jason.encode!(%{"type" => "application"})] do
        assert {:error, changeset} =
                 Revisions.create_revision(revision_attrs(%{"elm_json" => json}))

        assert %{elm_json: ["is not an application's elm.json"]} = errors_on(changeset)
      end
    end

    test "rejects non-string fields" do
      assert {:error, changeset} =
               Revisions.create_revision(revision_attrs(%{"elm_code" => 1, "elm_json" => %{}}))

      assert %{elm_code: ["is invalid"], elm_json: ["is invalid"]} = errors_on(changeset)
    end
  end

  describe "get_revision/1" do
    test "returns nil for an unknown ID" do
      assert Revisions.get_revision(Id.generate()) == nil
    end

    test "loads an old ID stored as-is" do
      {:ok, _} =
        %Revision{id: "BLKmFsQHtXqa1"}
        |> Revision.changeset(revision_attrs())
        |> Repo.insert()

      assert %Revision{id: "BLKmFsQHtXqa1"} = Revisions.get_revision("BLKmFsQHtXqa1")
    end
  end
end
