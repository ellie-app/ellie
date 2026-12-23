defmodule EllieWeb.Router do
  use EllieWeb, :router

  pipeline :browser do
    plug :accepts, ["html"]

    # Phoenix's default adds frame-ancestors 'self', which keeps other sites
    # from showing embeds. Without accounts or sessions there is nothing for a
    # framing site to abuse.
    plug :put_secure_browser_headers, %{"content-security-policy" => "base-uri 'self'"}
    plug :redirect_subdomains
  end

  pipeline :api do
    plug :accepts, ["json"]
  end

  scope "/api", EllieWeb do
    pipe_through :api

    post "/revisions", RevisionController, :create
    get "/revisions/:id", RevisionController, :show
    get "/packages", PackageController, :search
    get "/packages/versions", PackageController, :versions
    get "/packages/:author/:project/:version", PackageController, :show
  end

  # Called by other sites, which may not ask for JSON by type.
  scope "/", EllieWeb do
    get "/oembed", OembedController, :show
  end

  scope "/", EllieWeb do
    pipe_through :browser

    get "/", AppController, :home
    get "/new", AppController, :editor
    get "/embed", AppController, :embed
    get "/embed/:id", AppController, :embed
    get "/licenses", AppController, :licenses
    get "/terms", AppController, :terms
    get "/:id", AppController, :editor

    # Addresses from old Ellie, in links all over the web.
    get "/a/example/v1", AppController, :editor
    get "/a/terms/:version", AppController, :terms
    get "/embed/:project/:number", AppController, :old_embed
    get "/:project/:number", AppController, :old_editor
  end

  # www. and any other name below the site's lead to the site. Only its pages:
  # a page that is still open there can go on saving.
  defp redirect_subdomains(conn, _opts) do
    if String.ends_with?(conn.host, "." <> EllieWeb.Endpoint.host()) do
      query = if conn.query_string == "", do: "", else: "?" <> conn.query_string

      conn
      |> put_status(:moved_permanently)
      |> Phoenix.Controller.redirect(
        external: EllieWeb.Endpoint.url() <> conn.request_path <> query
      )
      |> halt()
    else
      conn
    end
  end
end
