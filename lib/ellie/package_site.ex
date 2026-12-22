defmodule Ellie.PackageSite do
  @moduledoc """
  package.elm-lang.org sends no CORS headers, so the browser reaches it
  through us. Keeps `search.json` (every package's latest release) for an hour.
  When a refresh fails, the copy it has is served instead. Requests are
  serialized here, so a burst of visitors makes one upstream fetch.
  """
  use GenServer

  @search_url "https://package.elm-lang.org/search.json"

  def start_link(opts) do
    GenServer.start_link(__MODULE__, nil, name: Keyword.get(opts, :name, __MODULE__))
  end

  @doc "search.json's bytes, as package.elm-lang.org serves them."
  @spec search(GenServer.server()) :: {:ok, binary()} | :error
  def search(server \\ __MODULE__), do: GenServer.call(server, :search, 30_000)

  @impl true
  def init(nil), do: {:ok, nil}

  @impl true
  def handle_call(:search, _from, cached) do
    now = System.monotonic_time(:millisecond)
    ttl = ttl()

    case cached do
      {body, fetched_at} when now - fetched_at < ttl ->
        {:reply, {:ok, body}, cached}

      _ ->
        case fetch(@search_url) do
          {:ok, body} -> {:reply, {:ok, body}, {body, now}}
          :error when cached != nil -> {:reply, {:ok, elem(cached, 0)}, cached}
          :error -> {:reply, :error, nil}
        end
    end
  end

  defp fetch(url) do
    options =
      Keyword.merge(
        [decode_body: false, retry: false, receive_timeout: 10_000],
        Application.get_env(:ellie, :package_site_req_options, [])
      )

    case Req.get(url, options) do
      {:ok, %Req.Response{status: 200, body: body}} -> {:ok, body}
      _ -> :error
    end
  end

  defp ttl, do: Application.get_env(:ellie, :package_site_ttl, :timer.hours(1))
end
