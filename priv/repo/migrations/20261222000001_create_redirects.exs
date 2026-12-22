defmodule Ellie.Repo.Migrations.CreateRedirects do
  use Ecto.Migration

  def change do
    create table(:redirects, primary_key: false, options: "STRICT, WITHOUT ROWID") do
      add :path, :string, primary_key: true
      add :revision_id, references(:revisions, type: :string), null: false
    end
  end
end
