defmodule EllieWeb.FallbackController do
  @moduledoc """
  Turns `{:error, _}` from API actions into responses.
  """
  use EllieWeb, :controller

  # Schema field → API field, for error keys.
  @keys %{elm_code: :elmCode, html_code: :htmlCode, elm_json: :elmJson}

  def call(conn, {:error, %Ecto.Changeset{} = changeset}) do
    errors =
      changeset
      |> Ecto.Changeset.traverse_errors(fn {message, opts} ->
        Enum.reduce(opts, message, fn {key, value}, acc ->
          String.replace(acc, "%{#{key}}", to_string(value))
        end)
      end)
      |> Map.new(fn {field, messages} -> {Map.get(@keys, field, field), messages} end)

    conn
    |> put_status(:unprocessable_entity)
    |> json(%{errors: errors})
  end

  def call(conn, {:error, :not_found}) do
    conn
    |> put_status(:not_found)
    |> put_view(json: EllieWeb.ErrorJSON)
    |> render(:"404")
  end
end
