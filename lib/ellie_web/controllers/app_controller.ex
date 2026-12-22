defmodule EllieWeb.AppController do
  @moduledoc """
  Serves the HTML pages `vite build` writes to priv/static: the Elm apps,
  `index.html` (the editor) and `embed.html`, which read the revision ID from
  the URL, `terms.html` and `licenses.html`. In dev, Vite serves them on :8080
  instead.

  A revision's editor page also names it in `<title>` and points to its oEmbed
  (`EllieWeb.OembedController`). Link previews and embedding sites read the
  HTML without running the app, so these have to be in the page as served.
  """
  use EllieWeb, :controller

  alias Ellie.Revisions
  alias Ellie.Revisions.Id
  alias EllieWeb.OembedController

  def home(conn, _params), do: redirect(conn, to: ~p"/new")

  def editor(conn, %{"id" => id}) do
    with true <- Id.valid?(id),
         title when is_binary(title) <- Revisions.get_title(id) do
      page(conn, 200, "index.html", title: OembedController.display_title(title), oembed: id)
    else
      false -> send_resp(conn, :not_found, "Not Found")
      # The app says so.
      nil -> page(conn, 404, "index.html")
    end
  end

  def editor(conn, _params), do: page(conn, 200, "index.html")

  def embed(conn, %{"id" => id}) do
    if Id.valid?(id),
      do: page(conn, 200, "embed.html"),
      else: send_resp(conn, :not_found, "Not Found")
  end

  def embed(conn, _params), do: page(conn, 200, "embed.html")

  @doc "Where revisions were in Ellie's first years. Their links are still around."
  def old_editor(conn, params), do: redirect_old(conn, params, "/")
  def old_embed(conn, params), do: redirect_old(conn, params, "/embed/")

  defp redirect_old(conn, %{"project" => project, "number" => number}, path) do
    case Revisions.get_redirect(project, number) do
      nil -> page(conn, 404, "index.html")
      id -> conn |> put_status(:moved_permanently) |> redirect(to: path <> id)
    end
  end

  def terms(conn, _params), do: page(conn, 200, "terms.html")

  def licenses(conn, _params), do: page(conn, 200, "licenses.html")

  defp page(conn, status, file, head \\ []) do
    conn
    |> put_resp_content_type("text/html")
    |> put_resp_header("cache-control", "no-cache")
    |> send_resp(status, render_page(file, head))
  end

  defp render_page(file, []), do: File.read!(Path.join(dir(), file))

  defp render_page(file, title: title, oembed: id) do
    title = escape(title <> " · Ellie")

    link =
      ~s(<link rel="alternate" type="application/json+oembed" href="#{escape(OembedController.discovery_href(id))}" title="#{title}" />)

    render_page(file, [])
    |> String.replace(~r{<title>.*?</title>}s, "<title>#{title}</title>", global: false)
    |> String.replace("</head>", "  #{link}\n  </head>", global: false)
  end

  defp escape(text), do: text |> Phoenix.HTML.html_escape() |> Phoenix.HTML.safe_to_string()

  defp dir do
    Application.get_env(:ellie, :app_pages_dir) || Application.app_dir(:ellie, "priv/static")
  end
end
