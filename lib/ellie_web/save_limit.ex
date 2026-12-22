defmodule EllieWeb.SaveLimit do
  @moduledoc """
  A plug that keeps a script from filling the disk: each address can save 10 MB
  in ten minutes. Half of all projects are smaller than 3 KB, so a whole class
  behind one address can keep saving.

  The sizes are kept in memory, and start over for everyone together.
  """
  use Agent

  import Plug.Conn

  @behaviour Plug

  @bytes 10_000_000
  @seconds 600

  def start_link(_opts), do: Agent.start_link(fn -> {now(), %{}} end, name: __MODULE__)

  @impl Plug
  def init(opts), do: opts

  @impl Plug
  def call(conn, _opts) do
    size =
      for {_field, value} <- conn.body_params, is_binary(value), reduce: 0 do
        sum -> sum + byte_size(value)
      end

    if saved(address(conn), size) <= @bytes do
      conn
    else
      conn
      |> put_resp_header("retry-after", "#{@seconds}")
      |> put_status(:too_many_requests)
      |> Phoenix.Controller.json(%{errors: %{detail: "Too much saved in a short time"}})
      |> halt()
    end
  end

  # What this address has saved, with this.
  defp saved(address, size) do
    Agent.get_and_update(__MODULE__, fn {since, saved} ->
      {since, saved} = if now() - since < @seconds, do: {since, saved}, else: {now(), %{}}
      saved = Map.update(saved, address, size, &(&1 + size))
      {saved[address], {since, saved}}
    end)
  end

  defp now, do: System.monotonic_time(:second)

  # Fly's proxy says who it's calling for. An IPv6 customer usually has a whole
  # /64, so that counts as one address.
  defp address(conn) do
    with [client] <- get_req_header(conn, "fly-client-ip"),
         {:ok, ip} <- :inet.parse_address(String.to_charlist(client)) do
      network(ip)
    else
      _ -> network(conn.remote_ip)
    end
  end

  defp network({a, b, c, d, _, _, _, _}), do: {a, b, c, d}
  defp network(ipv4), do: ipv4
end
