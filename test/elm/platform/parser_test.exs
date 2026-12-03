defmodule Elm.Platform.ParserTest do
  use ExUnit.Case, async: true

  alias Elm.Platform.Parser

  test "module_path follows the module header" do
    assert Parser.module_path("module Main exposing (..)") == "Main.elm"
    assert Parser.module_path("port module Foo.Bar exposing (x)") == "Foo/Bar.elm"
    assert Parser.module_path("effect module Task where { command = MyCmd }") == "Task.elm"
    assert Parser.module_path("module   Foo.Bar.Baz\n  exposing (..)") == "Foo/Bar/Baz.elm"
    assert Parser.module_path("module A exposing (..)") == "A.elm"
  end

  test "module_path stops at the first segment that is not a module name" do
    assert Parser.module_path("module Foo.bar exposing (..)") == "Foo.elm"
  end

  test "module_path falls back to Main.elm without a leading header" do
    assert Parser.module_path("") == "Main.elm"
    assert Parser.module_path("import Html") == "Main.elm"
    assert Parser.module_path("-- c\nmodule Foo exposing (..)") == "Main.elm"
    assert Parser.module_path("module\nFoo exposing (..)") == "Main.elm"
  end
end
