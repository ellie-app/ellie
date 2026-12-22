defmodule EllieWeb.RevisionControllerTest do
  use EllieWeb.ConnCase

  import Ellie.RevisionsFixtures

  alias Ellie.Revisions.Id

  defp params(overrides \\ %{}) do
    Map.merge(
      %{
        "title" => "Counter",
        "elmCode" => "module Main exposing (main)\n",
        "htmlCode" => "<main></main>",
        "elmJson" => elm_json()
      },
      overrides
    )
  end

  describe "POST /api/revisions" do
    test "saves the revision and answers with it and where to load it", %{conn: conn} do
      conn = post(conn, ~p"/api/revisions", params())

      assert %{"id" => id} = body = json_response(conn, 201)
      assert Id.valid?(id)
      assert get_resp_header(conn, "location") == ["/api/revisions/#{id}"]

      assert %{
               "title" => "Counter",
               "elmCode" => "module Main exposing (main)\n",
               "htmlCode" => "<main></main>",
               "insertedAt" => _
             } = body

      assert body["elmJson"] == elm_json()
    end

    test "names invalid fields as the API does", %{conn: conn} do
      conn = post(conn, ~p"/api/revisions", params(%{"elmCode" => "", "elmJson" => "{"}))

      assert json_response(conn, 422) == %{
               "errors" => %{"elmCode" => ["can't be blank"], "elmJson" => ["is not valid JSON"]}
             }
    end

    test "ignores fields the API doesn't have, including an ID", %{conn: conn} do
      conn = post(conn, ~p"/api/revisions", params(%{"id" => "BLKmFsQHtXqa1", "elm_code" => "x"}))

      assert %{"id" => id, "elmCode" => "module Main exposing (main)\n"} =
               json_response(conn, 201)

      assert id != "BLKmFsQHtXqa1"
    end

    test "stops an address after 10 MB in ten minutes, and only that one", %{conn: conn} do
      save = fn address ->
        conn
        |> put_req_header("fly-client-ip", address)
        |> post(~p"/api/revisions", params(%{"elmCode" => String.duplicate("x", 2_500_000)}))
      end

      for n <- 1..3, do: assert(json_response(save.("2001:db8:1:2::#{n}"), 201))

      # The same customer: IPv6 addresses are given out by the /64.
      refused = save.("2001:db8:1:2:3::4")
      assert json_response(refused, 429)["errors"]["detail"]
      assert get_resp_header(refused, "retry-after") == ["600"]

      assert json_response(save.("2001:db8:1:3::1"), 201)
      assert json_response(save.("203.0.113.7"), 201)
    end

    test "refuses bodies over 1 MB", %{conn: conn} do
      huge = params(%{"elmCode" => String.duplicate("x", 1_000_001)})

      assert_error_sent 413, fn ->
        conn
        |> put_req_header("content-type", "application/json")
        |> post(~p"/api/revisions", Jason.encode!(huge))
      end
    end
  end

  describe "GET /api/revisions/:id" do
    test "loads a saved revision, cacheable forever", %{conn: conn} do
      saved = conn |> post(~p"/api/revisions", params()) |> json_response(201)

      conn = get(build_conn(), ~p"/api/revisions/#{saved["id"]}")

      assert json_response(conn, 200) == saved
      assert get_resp_header(conn, "cache-control") == ["public, max-age=31536000, immutable"]
    end

    test "is not found for an unknown ID", %{conn: conn} do
      conn = get(conn, ~p"/api/revisions/#{Id.generate()}")
      assert json_response(conn, 404) == %{"errors" => %{"detail" => "Not Found"}}
    end
  end
end
