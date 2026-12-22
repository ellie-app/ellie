defmodule EllieWeb.OembedController do
  @moduledoc """
  [oEmbed](https://oembed.com): sites like Discourse turn a pasted revision
  link into an embedded Ellie by asking `/oembed?url=<link>`. The editor page
  points here with a `<link rel="alternate" type="application/json+oembed">`
  (see `discovery_href/1`).

  Old Ellie took `width` and `height`; the spec's `maxwidth` and `maxheight`
  cap them.
  """
  use EllieWeb, :controller

  alias Ellie.Revisions
  alias Ellie.Revisions.Id

  @width 800
  @height 400

  def show(conn, %{"format" => format}) when format != "json" do
    send_resp(conn, :not_implemented, "")
  end

  def show(conn, %{"url" => url} = params) when is_binary(url) do
    with {:ok, id} <- revision_id(url),
         title when is_binary(title) <- Revisions.get_title(id) do
      width = size(params, "width", "maxwidth", @width)
      height = size(params, "height", "maxheight", @height)

      json(conn, %{
        version: "1.0",
        type: "rich",
        provider_name: "Ellie",
        provider_url: EllieWeb.Endpoint.url(),
        title: display_title(title),
        width: width,
        height: height,
        html:
          ~s(<iframe src="#{EllieWeb.Endpoint.url()}/embed/#{id}" width="#{width}" height="#{height}" frameborder="0" allowtransparency="true"></iframe>)
      })
    else
      _ -> send_resp(conn, :not_found, "")
    end
  end

  def show(conn, _params), do: send_resp(conn, :bad_request, "")

  @doc "Where a client asks for the embed of the revision `id`."
  def discovery_href(id) do
    EllieWeb.Endpoint.url() <>
      "/oembed?" <> URI.encode_query(url: EllieWeb.Endpoint.url() <> "/" <> id)
  end

  @doc "How a revision's title reads outside the editor."
  def display_title(title) do
    case String.trim(title) do
      "" -> "Untitled"
      trimmed -> trimmed
    end
  end

  # A link to a revision on this site, as the editor (`/<id>`) or the embed
  # (`/embed/<id>`).
  defp revision_id(url) do
    uri = URI.parse(url)
    segments = String.split(String.trim(uri.path || "", "/"), "/")

    with true <- uri.host == URI.parse(EllieWeb.Endpoint.url()).host,
         {:ok, id} <- id_segment(segments),
         true <- Id.valid?(id) do
      {:ok, id}
    else
      _ -> :error
    end
  end

  defp id_segment([id]), do: {:ok, id}
  defp id_segment(["embed", id]), do: {:ok, id}
  defp id_segment(_), do: :error

  defp size(params, key, max_key, default) do
    value = positive(params[key]) || default

    case positive(params[max_key]) do
      nil -> value
      max -> min(value, max)
    end
  end

  defp positive(value) when is_binary(value) do
    case Integer.parse(value) do
      {n, ""} when n > 0 -> n
      _ -> nil
    end
  end

  defp positive(_), do: nil
end
