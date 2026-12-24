defmodule EllieWeb do
  @moduledoc """
  The web interface: a JSON API under `/api` plus the Elm apps Vite builds.

      use EllieWeb, :controller
  """

  def static_paths,
    do: ~w(favicon.ico favicon.svg icon-192.png icon-512.png manifest.webmanifest robots.txt)

  def router do
    quote do
      use Phoenix.Router, helpers: false

      import Plug.Conn
      import Phoenix.Controller
    end
  end

  def controller do
    quote do
      use Phoenix.Controller, formats: [:json]

      import Plug.Conn

      unquote(verified_routes())
    end
  end

  def verified_routes do
    quote do
      use Phoenix.VerifiedRoutes,
        endpoint: EllieWeb.Endpoint,
        router: EllieWeb.Router,
        statics: EllieWeb.static_paths()
    end
  end

  defmacro __using__(which) when is_atom(which) do
    apply(__MODULE__, which, [])
  end
end
