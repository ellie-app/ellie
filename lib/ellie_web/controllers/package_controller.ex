defmodule EllieWeb.PackageController do
  use EllieWeb, :controller

  alias Ellie.PackageSite

  @doc "package.elm-lang.org's search.json: every package's latest release."
  def search(conn, _params) do
    case PackageSite.search() do
      {:ok, body} ->
        conn
        |> put_resp_content_type("application/json")
        |> put_resp_header("cache-control", "public, max-age=3600")
        |> send_resp(200, body)

      :error ->
        conn
        |> put_status(:bad_gateway)
        |> json(%{errors: %{detail: "package.elm-lang.org is unavailable"}})
    end
  end
end
