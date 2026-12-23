module Ellie.Ui.Badge exposing (Color(..), view)

import Html exposing (Html)
import Html.Attributes as Attributes
import Svg
import Svg.Attributes


type Color
    = Green
    | Yellow
    | Red


{-| A pill with a status dot.
-}
view : { color : Color, label : String } -> Html msg
view { color, label } =
    let
        classes =
            case color of
                Green ->
                    { pill = "bg-ctp-green/10 text-ctp-green", dot = "fill-ctp-green" }

                Yellow ->
                    { pill = "bg-ctp-yellow/10 text-ctp-yellow", dot = "fill-ctp-yellow animate-pulse" }

                Red ->
                    { pill = "bg-ctp-red/10 text-ctp-red", dot = "fill-ctp-red" }
    in
    Html.span [ Attributes.class ("inline-flex items-center gap-x-1.5 rounded-full px-2 py-1 text-xs font-medium whitespace-nowrap " ++ classes.pill) ]
        [ Svg.svg [ Svg.Attributes.viewBox "0 0 6 6", Svg.Attributes.class ("size-1.5 " ++ classes.dot) ]
            [ Svg.circle [ Svg.Attributes.r "3", Svg.Attributes.cx "3", Svg.Attributes.cy "3" ] [] ]
        , Html.text label
        ]
