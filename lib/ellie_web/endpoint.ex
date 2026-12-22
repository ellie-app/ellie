defmodule EllieWeb.Endpoint do
  use Phoenix.Endpoint, otp_app: :ellie

  # `vite build` (mix assets.build) writes priv/static, with a .br and a .gz of
  # what compresses. Its HTML pages are served by EllieWeb.AppController, not
  # from here.
  #
  # The files in assets/ have a hash of their content in their names, so a
  # browser or CDN that has one never has to ask for it again.
  plug Plug.Static,
    at: "/assets",
    from: {:ellie, "priv/static/assets"},
    brotli: true,
    gzip: true,
    cache_control_for_etags: "public, max-age=31536000, immutable"

  plug Plug.Static,
    at: "/",
    from: :ellie,
    brotli: true,
    gzip: true,
    only: EllieWeb.static_paths(),
    raise_on_missing_only: code_reloading?

  if code_reloading? do
    plug Phoenix.CodeReloader
    plug Phoenix.Ecto.CheckRepoStatus, otp_app: :ellie
  end

  plug Plug.RequestId
  plug Plug.Telemetry, event_prefix: [:phoenix, :endpoint]

  # A revision is its Elm, HTML and elm.json; 1 MB fits every revision
  # Ellie has ever saved but two.
  plug Plug.Parsers,
    parsers: [:json],
    pass: ["*/*"],
    length: 1_000_000,
    json_decoder: Phoenix.json_library()

  plug Plug.Head
  plug EllieWeb.Router
end
