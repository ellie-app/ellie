module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)
import Random


type Msg
    = Roll
    | Rolled Int


main : Program () Int Msg
main =
    Browser.element
        { init = \_ -> ( 1, Cmd.none )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


update : Msg -> Int -> ( Int, Cmd Msg )
update msg face =
    case msg of
        Roll ->
            ( face, Random.generate Rolled (Random.int 1 6) )

        Rolled newFace ->
            ( newFace, Cmd.none )


view : Int -> Html Msg
view face =
    div []
        [ button [ onClick Roll ] [ text "Roll" ]
        , text (String.fromInt face)
        ]
