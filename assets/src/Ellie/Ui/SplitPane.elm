module Ellie.Ui.SplitPane exposing (Config, Direction(..), Pane(..), view)

import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Encode as Encode


type Direction
    = Horizontal
    | Vertical


type Pane
    = First
    | Second


{-| `ratio` places the divider, 0–1; each pane keeps at least its `minSize`
in px. A `collapsed` pane shrinks to its `minSize` while the divider narrows
away, until it opens again at `ratio`.
-}
type alias Config msg =
    { direction : Direction
    , ratio : Float
    , originalRatio : Float
    , minSize : { first : Int, second : Int }
    , collapsed : Maybe Pane
    , onResize : Float -> msg
    , first : Html msg
    , second : Html msg
    }


view : Config msg -> Html msg
view config =
    let
        classes =
            case config.direction of
                Horizontal ->
                    { group = "flex h-full w-full flex-row overflow-hidden"
                    , panel = "h-full min-w-0"
                    , divider = "w-2 cursor-ew-resize before:-inset-x-1 before:inset-y-0"
                    , grip = "h-8 w-0.5"
                    }

                Vertical ->
                    { group = "flex h-full w-full flex-col overflow-hidden"
                    , panel = "w-full min-h-0"
                    , divider = "h-2 cursor-ns-resize before:-inset-y-1 before:inset-x-0"
                    , grip = "h-0.5 w-8"
                    }
    in
    Html.node "ellie-split-pane"
        [ Attributes.class classes.group
        , Attributes.property "isVertical" (Encode.bool (config.direction == Vertical))
        , Attributes.property "ratio" (Encode.float config.ratio)
        , Attributes.property "originalRatio" (Encode.float config.originalRatio)
        , Attributes.property "firstMinSize" (Encode.int config.minSize.first)
        , Attributes.property "secondMinSize" (Encode.int config.minSize.second)
        , Attributes.property "collapsed"
            (case config.collapsed of
                Just First ->
                    Encode.string "first"

                Just Second ->
                    Encode.string "second"

                Nothing ->
                    Encode.null
            )
        , Events.on "resize" (Decode.map config.onResize (Decode.at [ "target", "ratio" ] Decode.float))
        ]
        [ Html.div [ Attributes.class classes.panel ] [ config.first ]
        , Html.div
            [ Attributes.class ("group relative z-10 flex shrink-0 touch-none items-center justify-center bg-ctp-crust before:absolute before:content-[''] hover:bg-ctp-surface0 data-dragging:bg-ctp-surface0 " ++ classes.divider)
            , Attributes.attribute "role" "separator"
            , Attributes.attribute "aria-orientation"
                (case config.direction of
                    Horizontal ->
                        "vertical"

                    Vertical ->
                        "horizontal"
                )
            , Attributes.title "Drag to resize, double-click to reset"
            ]
            [ Html.div [ Attributes.class ("rounded-full bg-ctp-overlay0 group-hover:bg-ctp-mauve group-data-dragging:bg-ctp-mauve " ++ classes.grip) ] [] ]
        , Html.div [ Attributes.class classes.panel ] [ config.second ]
        ]
