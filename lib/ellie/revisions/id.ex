defmodule Ellie.Revisions.Id do
  @moduledoc """
  Revision IDs are the strings in share URLs (`/<id>`), stored as-is.

  Ellie's earlier IDs are 64-bit numbers written in PrettyId's 49-character
  alphabet, with an `a1` suffix since 2018 (`BLKmFsQHtXqa1`). Those numbers
  pass 2^53, so they stay strings here. New IDs are 12 random characters
  from the same alphabet. It has no `a` or `1`, so a new ID can never end in
  `a1` and collide with an old one.
  """

  @alphabet ~c"23456789bcdfghjkmnpqrstvwxyzBCDFGHJKLMNPQRSTVWXYZ"
  @length 12

  # The largest multiple of the alphabet's size that fits in a byte; bytes at
  # or above it are dropped so every character is equally likely.
  @limit div(256, length(@alphabet)) * length(@alphabet)

  @doc "A new random ID."
  @spec generate() :: String.t()
  def generate, do: generate([])

  defp generate(acc) when length(acc) == @length, do: List.to_string(acc)

  defp generate(acc) do
    chars =
      for <<byte <- :crypto.strong_rand_bytes(@length)>>, byte < @limit do
        Enum.at(@alphabet, rem(byte, length(@alphabet)))
      end

    generate(Enum.take(acc ++ chars, @length))
  end

  @doc """
  Whether `id` is shaped like a revision ID, new or old. Paths that aren't IDs
  (`favicon.png`, `api`) are not.
  """
  @spec valid?(String.t()) :: boolean()
  def valid?(id), do: Regex.match?(~r/\A[#{@alphabet}]{1,24}(a1)?\z/, id)
end
