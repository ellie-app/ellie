defmodule EllieWeb.ErrorHTML do
  @moduledoc """
  Errors on HTML requests render as plain status text, e.g. "Not Found".

  See config/config.exs.
  """

  def render(template, _assigns) do
    Phoenix.Controller.status_message_from_template(template)
  end
end
