defmodule EllieWeb.PackageControllerTest do
  # Stubs package.elm-lang.org for the app's shared Ellie.PackageSite.
  use EllieWeb.ConnCase, async: false

  alias Ellie.PackageSite

  # A fresh server, without a copy from an earlier test, answered by `plug`.
  defp stub_package_site(plug) do
    :ok = Supervisor.terminate_child(Ellie.Supervisor, PackageSite)
    {:ok, server} = Supervisor.restart_child(Ellie.Supervisor, PackageSite)
    Req.Test.stub(PackageSite, plug)
    Req.Test.allow(PackageSite, self(), server)
  end

  test "serves package.elm-lang.org's search.json", %{conn: conn} do
    body = ~s([{"name":"elm/core","summary":"Core","license":"BSD-3-Clause","version":"1.0.5"}])
    stub_package_site(&Plug.Conn.send_resp(&1, 200, body))

    conn = get(conn, ~p"/api/packages")

    assert response(conn, 200) == body
    assert response_content_type(conn, :json)
    assert get_resp_header(conn, "cache-control") == ["public, max-age=3600"]
  end

  test "is a bad gateway while package.elm-lang.org is down", %{conn: conn} do
    stub_package_site(&Plug.Conn.send_resp(&1, 502, ""))

    assert json_response(get(conn, ~p"/api/packages"), 502)["errors"]["detail"] =~ "unavailable"
  end
end
