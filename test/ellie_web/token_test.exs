defmodule EllieWeb.TokenTest do
  use ExUnit.Case, async: true

  alias Plug.Crypto.KeyGenerator
  alias Plug.Crypto.MessageVerifier

  # Phoenix 1.3 signed `%{data: data, signed: ms}` with a PBKDF2 key derived
  # from the endpoint's secret_key_base. Users keep those tokens in
  # localStorage forever (`max_age: :infinity`), so they must keep verifying.
  test "verifies tokens in the Phoenix 1.3 format" do
    secret_key_base = EllieWeb.Endpoint.config(:secret_key_base)

    key =
      KeyGenerator.generate(secret_key_base, "EllieWeb.Token",
        iterations: 1000,
        length: 32,
        digest: :sha256
      )

    signed_at = System.system_time(:millisecond) - 3 * 365 * 24 * 60 * 60 * 1000
    message = :erlang.term_to_binary(%{data: "workspace-id", signed: signed_at})
    legacy_token = MessageVerifier.sign(message, key)

    assert EllieWeb.Token.verify(legacy_token) == {:ok, "workspace-id"}
  end

  test "round-trips newly signed tokens" do
    assert "workspace-id" |> EllieWeb.Token.sign() |> EllieWeb.Token.verify() ==
             {:ok, "workspace-id"}
  end
end
