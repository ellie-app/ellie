defmodule Ellie.Revisions.Revision do
  @moduledoc """
  One saved version of a project: its title, `Main.elm`, `index.html` and
  `elm.json`. Revisions never change; saving again makes a new one.
  """

  use Ecto.Schema
  import Ecto.Changeset

  @type t :: %__MODULE__{}

  @primary_key {:id, :string, autogenerate: false}
  schema "revisions" do
    field :title, :string, default: ""
    field :elm_code, :string
    field :html_code, :string, default: ""
    field :elm_json, :string
    timestamps(type: :utc_datetime_usec, updated_at: false)
  end

  @doc """
  The title and HTML may be empty (an untitled project, no extra markup); the
  Elm code may not. `elm_json` is the application elm.json the code compiles
  with, kept verbatim.
  """
  def changeset(revision, attrs) do
    revision
    |> cast(attrs, [:title, :html_code], empty_values: [])
    # A later cast inherits the earlier one's empty_values unless given its own.
    |> cast(attrs, [:elm_code, :elm_json], empty_values: empty_values())
    |> validate_required([:elm_code, :elm_json])
    |> validate_present([:title, :html_code])
    |> validate_length(:title, max: 255)
    |> validate_change(:elm_json, &validate_elm_json/2)
  end

  defp validate_present(changeset, fields) do
    Enum.reduce(fields, changeset, fn field, changeset ->
      if get_field(changeset, field) == nil,
        do: add_error(changeset, field, "can't be null", validation: :required),
        else: changeset
    end)
  end

  defp validate_elm_json(:elm_json, json) do
    case Jason.decode(json) do
      {:ok,
       %{
         "type" => "application",
         "elm-version" => version,
         "dependencies" => %{"direct" => direct, "indirect" => indirect}
       }}
      when is_binary(version) and is_map(direct) and is_map(indirect) ->
        []

      {:ok, _} ->
        [elm_json: "is not an application's elm.json"]

      {:error, _} ->
        [elm_json: "is not valid JSON"]
    end
  end
end
