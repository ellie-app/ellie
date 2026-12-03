defmodule EllieWeb.Endpoint do
  use Sentry.PlugCapture
  use Phoenix.Endpoint, otp_app: :ellie
  use Absinthe.Phoenix.Endpoint

  socket("/api/sockets", EllieWeb.Graphql.Socket, websocket: [timeout: 45_000], longpoll: false)

  # Code reloading can be explicitly enabled under the
  # :code_reloader configuration of your endpoint.
  if code_reloading? do
    socket("/phoenix/live_reload/socket", Phoenix.LiveReloader.Socket)
    plug(Phoenix.LiveReloader)
    plug(Phoenix.CodeReloader)
  end

  plug(Plug.Static,
    at: "/assets",
    from: :ellie,
    gzip: true,
    headers: %{"Service-Worker-Allowed" => "/", "Access-Control-Allow-Origin" => "*"}
  )

  plug(Plug.Logger)

  plug(Plug.Parsers,
    parsers: [:urlencoded, :multipart, :json],
    pass: ["*/*"],
    json_decoder: Jason
  )

  plug(Sentry.PlugContext)
  plug(Plug.MethodOverride)
  plug(Plug.Head)

  plug(:clear_cookies, [])

  plug(EllieWeb.Router)

  def clear_cookies(conn, _opts) do
    conn
    |> fetch_cookies()
    |> delete_cookie_if_present("_ga",
      domain: ".ellie-app.com",
      path: "/",
      http_only: false,
      secure: false
    )
    |> delete_cookie_if_present("_gid",
      domain: ".ellie-app.com",
      path: "/",
      http_only: false,
      secure: false
    )
    |> delete_cookie_if_present("ownedProjects",
      domain: ".ellie-app.com",
      path: "/",
      http_only: true,
      secure: true
    )
  end

  defp delete_cookie_if_present(conn, key, opts) do
    if Map.has_key?(conn.req_cookies, key) do
      delete_resp_cookie(conn, key, opts)
    else
      conn
    end
  end
end
