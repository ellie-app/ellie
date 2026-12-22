module Main exposing (main)

import Browser
import Html exposing (Html, pre, text)
import Http
import Json.Decode as D


type Model
    = Loading
    | Loaded (List String)
    | Failed


type Msg
    = Got (Result Http.Error (List String))


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( Loading, Http.get { url = "https://example.com/names.json", expect = Http.expectJson Got (D.list D.string) } )
        , update = \(Got r) _ -> ( Result.map Loaded r |> Result.withDefault Failed, Cmd.none )
        , subscriptions = \_ -> Sub.none
        , view = view
        }


view : Model -> Html Msg
view model =
    case model of
        Loading ->
            text "Loading"

        Loaded names ->
            pre [] [ text (String.join "\n" names) ]

        Failed ->
            text "Failed"
