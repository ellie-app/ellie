module Main exposing (main)

import Html exposing (..)
import Html.Attributes exposing (..)


main =
    div [ style "color" "red" ] [ text (String.fromInt (max 1 2)) ]
        |> always (span [] [ text "x" ])
        |> (\_ -> Html.text title)
