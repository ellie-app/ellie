defmodule Ellie.Repo.Migrations.CreateRevisions do
  use Ecto.Migration

  def change do
    create table(:revisions, primary_key: false, options: "STRICT") do
      add :id, :string, primary_key: true
      add :title, :string, null: false, default: ""
      add :elm_code, :text, null: false
      add :html_code, :text, null: false
      add :elm_json, :text, null: false
      timestamps(type: :utc_datetime_usec, updated_at: false)
    end
  end
end
