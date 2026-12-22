module Main exposing (main)

import Css exposing (..)
import Html.Styled exposing (Html, button, div, text, toUnstyled)
import Html.Styled.Attributes exposing (css)


main =
    toUnstyled view


view : Html msg
view =
    div [ css [ displayFlex, padding (px 20), backgroundColor (hex "eee") ] ]
        [ button [ css [ color (rgb 250 0 0), hover [ color (rgb 0 0 250) ] ] ] [ text "styled" ] ]
