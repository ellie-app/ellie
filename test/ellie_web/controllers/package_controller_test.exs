defmodule EllieWeb.PackageControllerTest do
  # Stubs package.elm-lang.org for the app's shared Ellie.PackageSite.
  use EllieWeb.ConnCase, async: false

  import Ellie.PackagesFixtures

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

  test "serves package.elm-lang.org's list of versions", %{conn: conn} do
    body = ~s({"elm/core":["1.0.0","1.0.1"],  "elm/html":["1.0.0"]})
    stub_package_site(&Plug.Conn.send_resp(&1, 200, body))

    conn = get(conn, ~p"/api/packages/versions")

    assert response(conn, 200) == body
    assert response_content_type(conn, :json)
    assert get_resp_header(conn, "cache-control") == ["public, max-age=3600"]
  end

  describe "GET /api/packages/:author/:project/:version" do
    setup do
      Req.Test.set_req_test_to_shared()
      %{zip: package_zip("author-package-f8a2b3c", [{"elm.json", "{}"}])}
    end

    test "serves the package's files gzipped, cacheable forever", %{conn: conn, zip: zip} do
      name = "author/package"
      stub_package(name, sha1(zip), &Plug.Conn.send_resp(&1, 200, zip))

      conn = get(conn, "/api/packages/#{name}/1.0.0")

      assert response(conn, 200) == Ellie.Packages.Archive.pack([{"elm.json", "{}"}])
      assert get_resp_header(conn, "content-type") == ["application/octet-stream"]
      assert get_resp_header(conn, "content-encoding") == ["gzip"]
      assert get_resp_header(conn, "cache-control") == ["public, max-age=31536000, immutable"]
    end

    test "tells apart what was never there, what's gone, and what failed", %{conn: conn} do
      name = "author/package"
      stub_package(name, sha1(""), &Plug.Conn.send_resp(&1, 503, ""))
      failed = get(conn, "/api/packages/#{name}/1.0.0")
      assert json_response(failed, 502)["errors"]["detail"]
      refute Enum.join(get_resp_header(failed, "cache-control")) =~ "public"

      stub_package(name, sha1(""), &Plug.Conn.send_resp(&1, 404, ""))

      for {version, status} <- [{"1.0.0", 410}, {"2.0.0", 404}] do
        conn = get(conn, "/api/packages/#{name}/#{version}")
        assert json_response(conn, status)["errors"]["detail"]
        assert get_resp_header(conn, "cache-control") == ["public, max-age=3600"]
      end
    end
  end
end
