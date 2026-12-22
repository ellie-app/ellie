module Main exposing (main)

import Browser
import Html exposing (Html)
import Svg exposing (Svg)
import Svg.Attributes as Attributes
import Svg.Events


type alias Model =
    { radius : Float }


type Msg
    = Grew


main : Program () Model Msg
main =
    Browser.sandbox
        { init = { radius = 20 }
        , update = \Grew model -> { model | radius = model.radius + 5 }
        , view = view
        }


view : Model -> Html Msg
view model =
    Svg.svg
        [ Attributes.viewBox "0 0 200 200"
        , Attributes.width "200"
        , Attributes.height "200"
        ]
        [ Svg.circle
            [ Attributes.cx "100"
            , Attributes.cy "100"
            , Attributes.r (String.fromFloat model.radius)
            , Attributes.fill "#60b5cc"
            , Svg.Events.onClick Grew
            ]
            []
        , tangramPiece "0,0 100,0 50,50" "#f0ad00"
        ]


tangramPiece : String -> String -> Svg msg
tangramPiece points color =
    Svg.polygon [ Attributes.points points, Attributes.fill color ] []
