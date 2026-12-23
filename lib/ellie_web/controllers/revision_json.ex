defmodule EllieWeb.RevisionJSON do
  alias Ellie.Revisions.Revision

  def show(%{revision: %Revision{} = revision}) do
    %{
      id: revision.id,
      title: revision.title,
      elmCode: revision.elm_code,
      htmlCode: revision.html_code,
      elmJson: revision.elm_json,
      insertedAt: revision.inserted_at
    }
  end
end
