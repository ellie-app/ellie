defmodule EllieWeb.Router do
  use EllieWeb, :router

  pipeline :browser do
    plug :accepts, ["html"]

    # Phoenix's default adds frame-ancestors 'self', which keeps other sites
    # from showing embeds. Without accounts or sessions there is nothing for a
    # framing site to abuse.
    plug :put_secure_browser_headers, %{"content-security-policy" => "base-uri 'self'"}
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
    get "/:id", AppController, :editor
  end
end
