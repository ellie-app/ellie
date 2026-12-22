defmodule Ellie.PackagesFixtures do
  @moduledoc "Package zips, and stand-ins for the sites they come from."

  alias Ellie.PackageSite

  @doc "A name no other test uses. Versions that can't be had are remembered between tests."
  def package_name, do: "author/package-#{System.unique_integer([:positive])}"

  @doc "A zip like GitHub's: everything in one folder, and the commit as the comment."
  def package_zip(folder, files) do
    entries = [
      {~c"#{folder}/", "", info(:directory, "")}
      | for({path, bytes} <- files, do: {~c"#{folder}/#{path}", bytes, info(:regular, bytes)})
    ]

    options = [:memory, comment: ~c"f8a2b3c4d5e6f8a2b3c4", extra: [:extended_timestamp]]
    {:ok, {_, zip}} = :zip.create(~c"package.zip", entries, options)
    zip
  end

  defp info(type, bytes) do
    time = {{2020, 1, 1}, {0, 0, 0}}

    File.Stat.to_record(%File.Stat{
      type: type,
      mode: 0o644,
      size: byte_size(bytes),
      atime: time,
      mtime: time,
      ctime: time
    })
  end

  def sha1(bytes), do: :crypto.hash(:sha, bytes) |> Base.encode16(case: :lower)

  @doc """
  package.elm-lang.org has version 1.0.0 of `name`, whose zip had this hash, and
  1.0.0 of `old/package`, which is for Elm 0.18. `github` answers for the zip.
  The test gets a message with the path of every request but the list's.
  """
  def stub_package(name, hash, github) do
    test = self()
    endpoint = "/packages/#{name}/1.0.0/endpoint.json"
    elm_json = "/packages/#{name}/1.0.0/elm.json"

    Req.Test.stub(PackageSite, fn conn ->
      if conn.request_path != "/all-packages", do: send(test, {:asked, conn.request_path})

      case {conn.host, conn.request_path} do
        {"package.elm-lang.org", "/all-packages"} ->
          Req.Test.json(conn, %{name => ["1.0.0"], "old/package" => ["1.0.0"]})

        {"package.elm-lang.org", ^endpoint} ->
          Req.Test.json(conn, %{url: "https://github.com/#{name}/zipball/1.0.0/", hash: hash})

        {"package.elm-lang.org", ^elm_json} ->
          Plug.Conn.send_resp(conn, 200, "the site's elm.json")

        {"package.elm-lang.org", _} ->
          Plug.Conn.send_resp(conn, 500, "endpoint.json: getFileStatus: does not exist")

        {"github.com", _} ->
          github.(conn)
      end
    end)
  end
end
