defmodule EllieWeb.AppControllerTest do
  use EllieWeb.ConnCase, async: true

  import Ellie.RevisionsFixtures

  test "the editor is served at /new, and / redirects there", %{conn: conn} do
    assert redirected_to(get(conn, ~p"/")) == "/new"

    conn = get(conn, ~p"/new")
    assert html_response(conn, 200) =~ "editor page"
    assert html_response(conn, 200) =~ "<title>Ellie</title>"
    assert get_resp_header(conn, "cache-control") == ["no-cache"]
  end

  test "a revision's editor is titled after it and points to its oEmbed", %{conn: conn} do
    revision = revision_fixture(%{"title" => ~s(Tom & "Jerry")})
    html = html_response(get(conn, "/#{revision.id}"), 200)

    oembed =
      "#{EllieWeb.Endpoint.url()}/oembed?url=#{URI.encode_www_form("#{EllieWeb.Endpoint.url()}/#{revision.id}")}"

    assert html =~ "editor page"
    assert html =~ "<title>Tom &amp; &quot;Jerry&quot; · Ellie</title>"

    assert html =~
             ~s(<link rel="alternate" type="application/json+oembed" href="#{oembed}" title="Tom &amp; &quot;Jerry&quot; · Ellie" />\n  </head>)
  end

  test "an unknown revision ID, old or new, is the editor with a 404", %{conn: conn} do
    for path <- ["/BLKmFsQHtXqa1", "/3Fz8hKx", "/" <> Ellie.Revisions.Id.generate()] do
      html = html_response(get(conn, path), 404)
      assert html =~ "editor page"
      refute html =~ "oembed"
    end
  end

  test "the embed is served at /embed and /embed/:id", %{conn: conn} do
    for path <- ["/embed", "/embed/BLKmFsQHtXqa1"] do
      assert html_response(get(conn, path), 200) =~ "embed page"
    end
  end

  test "the licenses are served at /licenses", %{conn: conn} do
    assert html_response(get(conn, ~p"/licenses"), 200) =~ "licenses page"
  end

  test "any site can show an embed in an iframe", %{conn: conn} do
    conn = get(conn, "/embed/BLKmFsQHtXqa1")

    refute Enum.join(get_resp_header(conn, "content-security-policy")) =~ "frame-ancestors"
    assert get_resp_header(conn, "x-frame-options") == []
  end

  test "paths that aren't revision IDs are not found", %{conn: conn} do
    for path <- ["/favicon.png", "/main.js", "/embed/x.js"] do
      assert response(get(conn, path), 404) == "Not Found"
    end
  end
end
