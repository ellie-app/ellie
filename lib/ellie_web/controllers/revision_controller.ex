defmodule EllieWeb.RevisionController do
  use EllieWeb, :controller

  alias Ellie.Revisions

  action_fallback EllieWeb.FallbackController

  plug EllieWeb.SaveLimit when action == :create

  # API field → schema field. Absent fields keep the schema's defaults.
  @fields %{
    "title" => "title",
    "elmCode" => "elm_code",
    "htmlCode" => "html_code",
    "elmJson" => "elm_json"
  }

  def create(conn, params) do
    attrs =
      for {key, field} <- @fields, Map.has_key?(params, key), into: %{}, do: {field, params[key]}

    with {:ok, revision} <- Revisions.create_revision(attrs) do
      conn
      |> put_status(:created)
      |> put_resp_header("location", ~p"/api/revisions/#{revision.id}")
      |> render(:show, revision: revision)
    end
  end

  def show(conn, %{"id" => id}) do
    case Revisions.get_revision(id) do
      nil ->
        {:error, :not_found}

      revision ->
        # Revisions never change.
        conn
        |> put_resp_header("cache-control", "public, max-age=31536000, immutable")
        |> render(:show, revision: revision)
    end
  end
end
