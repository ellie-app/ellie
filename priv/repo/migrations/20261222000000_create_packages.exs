defmodule Ellie.Repo.Migrations.CreatePackages do
  use Ecto.Migration

  def change do
    create table(:packages, primary_key: false, options: "STRICT") do
      add :name, :string, primary_key: true
      add :version, :string, primary_key: true
      add :files, :binary, null: false
      timestamps(type: :utc_datetime_usec, updated_at: false)
    end
  end
end
