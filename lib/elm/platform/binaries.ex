defmodule Elm.Platform.Binaries do
  @moduledoc """
  Locates and installs the Elm toolchain binaries under `priv/bin/<version>`.
  """

  @elm_format_version "0.8.8"

  @spec path(version :: String.t(), name :: String.t()) :: Path.t()
  def path(version, name) do
    Path.join([bin_dir(), version, name])
  end

  @doc """
  Downloads every binary for the current platform that is not installed yet.
  """
  @spec install() :: :ok
  def install() do
    Enum.each(downloads(platform()), fn {version, name, url, format} ->
      install_one(version, name, url, format)
    end)
  end

  defp bin_dir(), do: Application.app_dir(:ellie, "priv/bin")

  defp platform() do
    arch = :erlang.system_info(:system_architecture) |> List.to_string()

    case {:os.type(), arch} do
      {{:unix, :linux}, "x86_64" <> _} -> :linux_x64
      {{:unix, :darwin}, "aarch64" <> _} -> :mac_arm64
      {{:unix, :darwin}, "x86_64" <> _} -> :mac_x64
      other -> raise "Elm binaries are not available for #{inspect(other)}"
    end
  end

  # The 0.18 toolchain only ships x64 builds; Apple Silicon runs them under Rosetta.
  defp downloads(platform) do
    {platform_018, format_018, elm_019, format_019} =
      case platform do
        :linux_x64 ->
          {"linux-64bit", "linux-x64", "linux-64-bit", "linux-x64"}

        :mac_x64 ->
          {"macos", "mac-x64", "mac-64-bit", "mac-x64"}

        :mac_arm64 ->
          {"macos", "mac-x64", "mac-64-bit-ARM", "mac-arm64"}
      end

    [
      {"0.18.0", "elm-make",
       "https://github.com/elm-lang/elm-platform/releases/download/0.18.0-exp/elm-platform-#{platform_018}.tar.gz",
       :tar_gz},
      {"0.18.0", "elm-format",
       "https://github.com/avh4/elm-format/releases/download/0.7.0-exp/elm-format-0.18-0.7.0-exp-#{format_018}.tgz",
       :tar_gz},
      {"0.19.1", "elm",
       "https://github.com/elm/compiler/releases/download/0.19.1/binary-for-#{elm_019}.gz",
       {:gz, "elm"}},
      {"0.19.1", "elm-format",
       "https://github.com/avh4/elm-format/releases/download/#{@elm_format_version}/elm-format-#{@elm_format_version}-#{format_019}.tgz",
       :tar_gz}
    ]
  end

  defp install_one(version, name, url, format) do
    dir = Path.join(bin_dir(), version)

    if File.exists?(Path.join(dir, name)) do
      IO.puts("==> Binary already exists: #{version}/#{name}")
    else
      IO.puts("==> Downloading #{url}")
      File.mkdir_p!(dir)
      body = Req.get!(url, decode_body: false, redirect_log_level: false).body

      case format do
        :tar_gz ->
          :ok = :erl_tar.extract({:binary, body}, [:compressed, {:cwd, String.to_charlist(dir)}])

        {:gz, file} ->
          File.write!(Path.join(dir, file), :zlib.gunzip(body))
      end

      # The 0.18 platform tarball contains macOS resource forks (`._elm-make`).
      dir |> Path.join("._*") |> Path.wildcard(match_dot: true) |> Enum.each(&File.rm!/1)
      dir |> File.ls!() |> Enum.each(&File.chmod!(Path.join(dir, &1), 0o755))
    end

    :ok
  end
end
