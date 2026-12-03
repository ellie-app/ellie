defmodule EllieWeb.PageController do
  use EllieWeb, :controller
  alias Ellie.Domain.Api
  alias Ellie.Types.PrettyId

  def assets_fallback(conn, _params), do: send_resp(conn, :not_found, "")

  def new_editor(conn, _params), do: render(conn, "editor.html")

  def existing_editor_old(conn, params), do: old_id_scheme_redirect(&editor_path/1, conn, params)

  def existing_editor(conn, _params), do: render(conn, "editor.html")

  def embed_old(conn, params), do: old_id_scheme_redirect(&embed_path/1, conn, params)
  def embed(conn, _params), do: render(conn, "embed.html")

  def terms(conn, params), do: render(conn, "terms/v#{Map.get(params, "version")}/index.html")

  defp editor_path(id), do: "/#{id}"
  defp embed_path(id), do: "/embed/#{id}"

  defp old_id_scheme_redirect(path_for, conn, %{
         "project_id" => project_id_param,
         "revision_number" => revision_number_param
       }) do
    with {:ok, project_id} <- PrettyId.cast(project_id_param),
         {revision_number, _} <- Integer.parse(revision_number_param),
         revision when not is_nil(revision) <- Api.retrieve_revision(project_id, revision_number) do
      conn
      |> put_status(:moved_permanently)
      |> redirect(to: path_for.(to_string(revision.id)))
      |> halt()
    else
      _ ->
        redirect(conn, to: path_for.("not-found"))
    end
  end
end
