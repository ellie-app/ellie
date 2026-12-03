defmodule EllieWeb.PageControllerTest do
  use EllieWeb.ConnCase

  test "GET / renders the editor shell", %{conn: conn} do
    conn = get(%{conn | host: "ellie-app.com"}, "/")
    assert html_response(conn, 200) =~ "/assets/editor.js"
  end

  test "GET on the www host redirects to the bare domain", %{conn: conn} do
    conn = get(%{conn | host: "www.ellie-app.com"}, "/abc")
    assert redirected_to(conn, 301) == "http://ellie-app.com/abc"
  end
end
