defmodule EllieWeb do
  @moduledoc """
  The entrypoint for defining your web interface, such
  as controllers, views, channels and so on.

  This can be used in your application as:

      use EllieWeb, :controller
      use EllieWeb, :view

  The definitions below will be executed for every view,
  controller, etc, so keep them short and clean, focused
  on imports, uses and aliases.

  Do NOT define functions inside the quoted expressions
  below. Instead, define any helper function in modules
  and import those modules here.
  """

  def controller do
    quote do
      use Phoenix.Controller, formats: [html: "View", json: "View"]
      import Plug.Conn
    end
  end

  def view do
    quote do
      use Phoenix.View, root: "lib/ellie_web/templates", pattern: "**/*", namespace: EllieWeb
      import Phoenix.HTML
      import Phoenix.VerifiedRoutes, only: [static_url: 2]
    end
  end

  def router do
    quote do
      use Phoenix.Router, helpers: false
      import Plug.Conn
      import Phoenix.Controller
    end
  end

  @doc """
  When used, dispatch to the appropriate controller/view/etc.
  """
  defmacro __using__(which) when is_atom(which) do
    apply(__MODULE__, which, [])
  end
end
