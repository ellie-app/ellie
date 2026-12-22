defmodule Ellie.Repo do
  use Ecto.Repo,
    otp_app: :ellie,
    adapter: Ecto.Adapters.SQLite3
end
