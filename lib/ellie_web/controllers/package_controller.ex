defmodule EllieWeb.PackageController do
  use EllieWeb, :controller

  alias Ellie.{Packages, PackageSite}

  @doc "package.elm-lang.org's search.json: every package's latest release."
  def search(conn, _params), do: package_site(conn, PackageSite.search())

  @doc "package.elm-lang.org's all-packages: every version of every package."
  def versions(conn, _params), do: package_site(conn, PackageSite.versions())

  defp package_site(conn, {:ok, body}) do
    conn
    |> put_resp_content_type("application/json")
    |> cache_for_an_hour()
    |> send_resp(200, body)
  end

  defp package_site(conn, :error),
    do: error(conn, :bad_gateway, "package.elm-lang.org is unavailable")

  @doc "A package version's files, as `Ellie.Packages.Archive.pack/1` describes."
  def show(conn, %{"author" => author, "project" => project, "version" => version}) do
    case Packages.get("#{author}/#{project}", version) do
      {:ok, files} ->
        # A published version never changes.
        conn
        |> put_resp_content_type("application/octet-stream", nil)
        |> put_resp_header("content-encoding", "gzip")
        |> put_resp_header("cache-control", "public, max-age=31536000, immutable")
        |> send_resp(200, files)

      {:error, :not_found} ->
        conn |> cache_for_an_hour() |> error(:not_found, "Elm 0.19 has no such package version")

      {:error, :gone} ->
        conn |> cache_for_an_hour() |> error(:gone, "GitHub no longer has this package version")

      {:error, :unavailable} ->
        error(conn, :bad_gateway, "The package can't be downloaded right now")
    end
  end

  defp cache_for_an_hour(conn),
    do: put_resp_header(conn, "cache-control", "public, max-age=3600")

  defp error(conn, status, detail),
    do: conn |> put_status(status) |> json(%{errors: %{detail: detail}})
end
