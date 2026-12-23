defmodule Ellie.RevisionsFixtures do
  @moduledoc "Revision attributes and records for tests."

  def elm_json do
    Jason.encode!(%{
      "type" => "application",
      "source-directories" => ["src"],
      "elm-version" => "0.19.3",
      "dependencies" => %{
        "direct" => %{"elm/browser" => "1.0.2", "elm/core" => "1.0.5", "elm/html" => "1.0.1"},
        "indirect" => %{
          "elm/json" => "1.1.4",
          "elm/time" => "1.0.0",
          "elm/url" => "1.0.0",
          "elm/virtual-dom" => "1.0.5"
        }
      },
      "test-dependencies" => %{"direct" => %{}, "indirect" => %{}}
    })
  end

  def revision_attrs(attrs \\ %{}) do
    Enum.into(attrs, %{
      "title" => "Counter",
      "elm_code" => "module Main exposing (main)\n\nimport Html\n\nmain = Html.text \"hi\"\n",
      "html_code" => "<main></main>",
      "elm_json" => elm_json()
    })
  end

  def revision_fixture(attrs \\ %{}) do
    {:ok, revision} = Ellie.Revisions.create_revision(revision_attrs(attrs))
    revision
  end

  @doc "Makes `path` an address `revision` had in Ellie's first years."
  def redirect_fixture(path, revision) do
    Ellie.Repo.insert_all("redirects", [%{path: path, revision_id: revision.id}])
  end
end
