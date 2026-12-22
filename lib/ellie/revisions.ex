defmodule Ellie.Revisions do
  @moduledoc """
  Saving and loading revisions by ID.
  """

  import Ecto.Query, only: [from: 2]

  alias Ellie.Repo
  alias Ellie.Revisions.{Id, Revision}

  @doc "Saves a new revision under a fresh ID."
  @spec create_revision(map()) :: {:ok, Revision.t()} | {:error, Ecto.Changeset.t()}
  def create_revision(attrs) do
    %Revision{id: Id.generate()}
    |> Revision.changeset(attrs)
    |> Repo.insert()
  end

  @spec get_revision(String.t()) :: Revision.t() | nil
  def get_revision(id), do: Repo.get(Revision, id)

  @doc """
  The ID of the revision at an address from Ellie's first years,
  `/<project>/<number>`, or nil. They came from old Ellie's database, and there
  are no new ones. A project's ID was written in two ways, so most revisions have
  two addresses.
  """
  @spec get_redirect(String.t(), String.t()) :: String.t() | nil
  def get_redirect(project, number) do
    Repo.one(
      from r in "redirects", where: r.path == ^"#{project}/#{number}", select: r.revision_id
    )
  end

  @doc "Just the title, without loading the code; nil when there is no such revision."
  @spec get_title(String.t()) :: String.t() | nil
  def get_title(id), do: Repo.one(from r in Revision, where: r.id == ^id, select: r.title)
end
