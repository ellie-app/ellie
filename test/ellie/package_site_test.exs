defmodule Ellie.PackageSiteTest do
  # Expired after every call (config/test.exs), so each search fetches.
  use ExUnit.Case, async: true

  alias Ellie.PackageSite

  setup do
    server = start_supervised!({PackageSite, name: nil})
    Req.Test.allow(PackageSite, self(), server)
    %{server: server}
  end

  test "passes search.json through byte for byte", %{server: server} do
    body = ~s([{"name":"elm/core","summary":"Core",  "version":"1.0.5"}])
    Req.Test.stub(PackageSite, &Plug.Conn.send_resp(&1, 200, body))

    assert PackageSite.search(server) == {:ok, body}
  end

  test "serves the last copy while package.elm-lang.org is down", %{server: server} do
    Req.Test.stub(PackageSite, &Plug.Conn.send_resp(&1, 200, "[]"))
    assert PackageSite.search(server) == {:ok, "[]"}

    Req.Test.stub(PackageSite, &Plug.Conn.send_resp(&1, 503, ""))
    assert PackageSite.search(server) == {:ok, "[]"}

    Req.Test.stub(PackageSite, &Req.Test.transport_error(&1, :econnrefused))
    assert PackageSite.search(server) == {:ok, "[]"}
  end

  test "keeps its two lists apart", %{server: server} do
    lists = fn -> {PackageSite.search(server), PackageSite.versions(server)} end

    Req.Test.stub(PackageSite, &Plug.Conn.send_resp(&1, 200, &1.request_path))
    assert lists.() == {{:ok, "/search.json"}, {:ok, "/all-packages"}}

    Req.Test.stub(PackageSite, &Plug.Conn.send_resp(&1, 503, ""))
    assert lists.() == {{:ok, "/search.json"}, {:ok, "/all-packages"}}
  end

  test "fails without a copy when package.elm-lang.org is down", %{server: server} do
    Req.Test.stub(PackageSite, &Plug.Conn.send_resp(&1, 500, ""))

    assert PackageSite.search(server) == :error
  end
end
