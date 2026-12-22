module Main exposing (main)

import Element exposing (Element, centerX, column, el, padding, rgb255, spacing, text)
import Element.Background as Background
import Element.Font as Font
import Html exposing (Html)


main : Html msg
main =
    Element.layout [] <|
        column [ centerX, spacing 20, padding 40 ]
            [ el [ Font.size 32, Font.bold ] (text "elm-ui")
            , el [ Background.color (rgb255 240 0 245), padding 10 ] (text "hello")
            ]
