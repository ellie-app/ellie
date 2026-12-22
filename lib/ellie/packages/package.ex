defmodule Ellie.Packages.Package do
  @moduledoc """
  One published version of an Elm package, with its files as
  `Ellie.Packages.Archive.pack/1` packs them.
  """

  use Ecto.Schema

  @primary_key false
  schema "packages" do
    field :name, :string, primary_key: true
    field :version, :string, primary_key: true
    field :files, :binary
    timestamps(type: :utc_datetime_usec, updated_at: false)
  end
end
