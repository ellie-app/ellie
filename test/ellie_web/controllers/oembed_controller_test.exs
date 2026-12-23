defmodule EllieWeb.OembedControllerTest do
  use EllieWeb.ConnCase, async: true

  import Ellie.RevisionsFixtures

  @site EllieWeb.Endpoint.url()

  setup do
    %{revision: revision_fixture(%{"title" => "Counter <demo>"})}
  end

  test "describes a revision link as an embed", %{conn: conn, revision: revision} do
    conn = get(conn, ~p"/oembed?#{[url: "#{@site}/#{revision.id}"]}")

    assert json_response(conn, 200) == %{
             "version" => "1.0",
             "type" => "rich",
             "provider_name" => "Ellie",
             "provider_url" => @site,
             "title" => "Counter <demo>",
             "width" => 800,
             "height" => 400,
             "html" =>
               ~s(<iframe src="#{@site}/embed/#{revision.id}" width="800" height="400" frameborder="0" allowtransparency="true"></iframe>)
           }
  end

  test "accepts embed links, sizes, and the spec's maximums", %{conn: conn, revision: revision} do
    query = [url: "#{@site}/embed/#{revision.id}/", width: "1000", height: "300", maxwidth: "600"]
    body = json_response(get(conn, ~p"/oembed?#{query}"), 200)

    assert {body["width"], body["height"]} == {600, 300}
    assert body["html"] =~ ~s(width="600" height="300")
  end

  test "accepts links from Ellie's first years", %{conn: conn, revision: revision} do
    redirect_fixture("8tsqnpLx7a1/1", revision)

    for path <- ["8tsqnpLx7a1/1", "embed/8tsqnpLx7a1/1"] do
      body = json_response(get(conn, ~p"/oembed?#{[url: "#{@site}/#{path}"]}"), 200)
      assert body["html"] =~ ~s(src="#{@site}/embed/#{revision.id}")
    end
  end

  test "calls an untitled revision Untitled", %{conn: conn} do
    revision = revision_fixture(%{"title" => "  "})
    body = json_response(get(conn, ~p"/oembed?#{[url: "#{@site}/#{revision.id}"]}"), 200)

    assert body["title"] == "Untitled"
  end

  test "knows only this site's revisions", %{conn: conn, revision: revision} do
    for url <- [
          "https://example.com/#{revision.id}",
          "#{@site}/#{Ellie.Revisions.Id.generate()}",
          "#{@site}/not-an-id!",
          "#{@site}/a/#{revision.id}",
          "#{@site}/embed",
          "#{@site}/"
        ] do
      assert response(get(conn, ~p"/oembed?#{[url: url]}"), 404) == ""
    end
  end

  test "answers only JSON, and needs a url", %{conn: conn, revision: revision} do
    xml = get(conn, ~p"/oembed?#{[url: "#{@site}/#{revision.id}", format: "xml"]}")
    assert response(xml, 501) == ""
    assert response(get(conn, ~p"/oembed"), 400) == ""
  end
end
