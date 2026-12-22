defmodule Ellie.PackageSite do
  @moduledoc """
  package.elm-lang.org sends no CORS headers, so the browser reaches it
  through us. Keeps `search.json` (every package's latest release) and
  `all-packages` (every version of every package) for an hour. When a refresh
  fails, the copy it has is served instead. Requests for these two are
  serialized here, so a burst of visitors makes one upstream fetch.
  """
  use GenServer

  @site "https://package.elm-lang.org"

  # The packages of the 112,000 projects saved on old Ellie are all under 18 MB.
  @max_zip 32_000_000

  def start_link(opts) do
    GenServer.start_link(__MODULE__, nil, name: Keyword.get(opts, :name, __MODULE__))
  end

  @doc "search.json's bytes, as package.elm-lang.org serves them."
  @spec search(GenServer.server()) :: {:ok, binary()} | :error
  def search(server \\ __MODULE__), do: GenServer.call(server, "/search.json", 30_000)

  @doc """
  all-packages' bytes, as package.elm-lang.org serves them: an object from
  package names to version numbers. It includes versions for Elm before 0.19.
  """
  @spec versions(GenServer.server()) :: {:ok, binary()} | :error
  def versions(server \\ __MODULE__), do: GenServer.call(server, "/all-packages", 30_000)

  @doc """
  The zip GitHub has for a package version, and the SHA-1 it had when the
  version was published. A version for Elm before 0.19 is `:not_found`, and one
  GitHub no longer has is `:gone`.
  """
  @spec zip(String.t(), String.t()) ::
          {:ok, binary(), String.t()} | {:error, :not_found | :gone | :unavailable}
  def zip(name, version) do
    with {:ok, url, hash} <- endpoint(name, version) do
      case get(url, into: &collect_zip/2) do
        {:ok, 200, zip} when byte_size(zip) <= @max_zip -> {:ok, zip, hash}
        {:ok, status, _} when status in [200, 404] -> {:error, :gone}
        _ -> {:error, :unavailable}
      end
    end
  end

  @doc "The elm.json a package version was published with."
  @spec elm_json(String.t(), String.t()) :: {:ok, binary()} | {:error, :unavailable}
  def elm_json(name, version) do
    case get("#{@site}/packages/#{name}/#{version}/elm.json") do
      {:ok, 200, body} -> {:ok, body}
      _ -> {:error, :unavailable}
    end
  end

  defp endpoint(name, version) do
    case get("#{@site}/packages/#{name}/#{version}/endpoint.json") do
      {:ok, 200, body} ->
        %{"url" => url, "hash" => hash} = Jason.decode!(body)
        {:ok, url, hash}

      {:ok, 404, _} ->
        {:error, :not_found}

      # Its answer for a version from before Elm 0.19: "getFileStatus: does not exist".
      {:ok, 500, body} ->
        {:error, if(body =~ "does not exist", do: :not_found, else: :unavailable)}

      _ ->
        {:error, :unavailable}
    end
  end

  # Stops soon after the limit, so a huge repository doesn't fill the memory.
  defp collect_zip({:data, data}, {request, response}) do
    response = %{response | body: response.body <> data}
    {if(byte_size(response.body) > @max_zip, do: :halt, else: :cont), {request, response}}
  end

  @impl true
  def init(nil), do: {:ok, %{}}

  @impl true
  def handle_call(path, _from, cached) do
    now = System.monotonic_time(:millisecond)
    ttl = ttl()

    case cached do
      %{^path => {body, fetched_at}} when now - fetched_at < ttl ->
        {:reply, {:ok, body}, cached}

      _ ->
        case {get(@site <> path), cached} do
          {{:ok, 200, body}, _} -> {:reply, {:ok, body}, Map.put(cached, path, {body, now})}
          {_, %{^path => {body, _}}} -> {:reply, {:ok, body}, cached}
          _ -> {:reply, :error, cached}
        end
    end
  end

  defp get(url, options \\ []) do
    options =
      [decode_body: false, retry: false, receive_timeout: 10_000]
      |> Keyword.merge(options)
      |> Keyword.merge(Application.get_env(:ellie, :package_site_req_options, []))

    case Req.get(url, options) do
      {:ok, %Req.Response{status: status, body: body}} -> {:ok, status, body}
      _ -> :error
    end
  end

  defp ttl, do: Application.get_env(:ellie, :package_site_ttl, :timer.hours(1))
end
