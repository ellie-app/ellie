defmodule Ellie.PackagesTest do
  # The app's own downloaders answer, so they need the stubs and the database.
  use Ellie.DataCase, async: false

  import Ellie.PackagesFixtures

  alias Ellie.Packages
  alias Ellie.Packages.Archive

  setup do
    Req.Test.set_req_test_to_shared()
    files = [{"elm.json", "{}"}, {"src/A.elm", "module A"}]
    zip = package_zip("author-package-f8a2b3c", files)
    %{name: package_name(), zip: zip, packed: Archive.pack(files)}
  end

  test "downloads a version once, also when many ask together", context do
    %{name: name, zip: zip, packed: packed} = context
    stub_package(name, sha1(zip), &Plug.Conn.send_resp(&1, 200, zip))

    1..20
    |> Task.async_stream(fn _ -> Packages.get(name, "1.0.0") end, max_concurrency: 20)
    |> Enum.each(&assert &1 == {:ok, {:ok, packed}})

    assert Packages.get(name, "1.0.0") == {:ok, packed}

    assert_received {:asked, "/packages/" <> _}
    assert_received {:asked, "/author/" <> _}
    refute_received {:asked, _}
  end

  test "follows the zip to a renamed repository", %{name: name} do
    renamed = package_zip("other-package-f8a2b3c", [{"elm.json", "{}"}])
    published = package_zip(String.replace(name, "/", "-") <> "-f8a2b3c", [{"elm.json", "{}"}])

    stub_package(name, sha1(published), fn
      %{request_path: "/author/" <> _} = conn ->
        conn
        |> Plug.Conn.put_resp_header("location", "https://github.com/other/package.zip")
        |> Plug.Conn.send_resp(301, "")

      conn ->
        Plug.Conn.send_resp(conn, 200, renamed)
    end)

    assert Packages.get(name, "1.0.0") == {:ok, Archive.pack([{"elm.json", "{}"}])}
  end

  test "gets elm.json from the package site when the zip has none", %{name: name} do
    zip = package_zip("author-package-f8a2b3c", [{"src/A.elm", "module A"}])
    stub_package(name, sha1(zip), &Plug.Conn.send_resp(&1, 200, zip))

    files = [{"elm.json", "the site's elm.json"}, {"src/A.elm", "module A"}]
    assert Packages.get(name, "1.0.0") == {:ok, Archive.pack(files)}
  end

  test "remembers that a version is gone", %{name: name, zip: zip} do
    stub_package(name, sha1(zip), &Plug.Conn.send_resp(&1, 404, "Not Found"))

    assert Packages.get(name, "1.0.0") == {:error, :gone}
    assert_received {:asked, "/author/" <> _}

    assert Packages.get(name, "1.0.0") == {:error, :gone}
    refute_received {:asked, "/author/" <> _}
  end

  test "a zip that isn't the published one is gone too", %{name: name, zip: zip} do
    stub_package(name, sha1("another"), &Plug.Conn.send_resp(&1, 200, zip))

    assert Packages.get(name, "1.0.0") == {:error, :gone}
    assert Packages.stored(name, "1.0.0") == nil
  end

  test "stops at a zip that would fill the memory", %{name: name} do
    huge = :binary.copy("x", 32_000_001)
    stub_package(name, sha1(huge), &Plug.Conn.send_resp(&1, 200, huge))

    assert Packages.get(name, "1.0.0") == {:error, :gone}
  end

  test "doesn't find versions nobody published, or for Elm 0.18", %{name: name, zip: zip} do
    stub_package(name, sha1(zip), &Plug.Conn.send_resp(&1, 200, zip))

    assert Packages.get(name, "1.0.1") == {:error, :not_found}
    assert Packages.get("no/package", "1.0.0") == {:error, :not_found}
    refute_received {:asked, _}

    assert Packages.get("old/package", "1.0.0") == {:error, :not_found}
  end

  test "tries again after a failure", %{name: name, zip: zip, packed: packed} do
    for failure <- [
          &Plug.Conn.send_resp(&1, 503, ""),
          &Req.Test.transport_error(&1, :timeout)
        ] do
      stub_package(name, sha1(zip), failure)
      assert Packages.get(name, "1.0.0") == {:error, :unavailable}
    end

    Req.Test.stub(Ellie.PackageSite, &Plug.Conn.send_resp(&1, 503, ""))
    assert Packages.get(name, "1.0.0") == {:error, :unavailable}

    stub_package(name, sha1(zip), &Plug.Conn.send_resp(&1, 200, zip))
    assert Packages.get(name, "1.0.0") == {:ok, packed}
  end
end
