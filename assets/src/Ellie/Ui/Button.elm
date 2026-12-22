module Ellie.Ui.Button exposing
    ( Config
    , Style(..)
    , iconOnly
    , view
    )

import Ellie.Ui.Icon as Icon exposing (Icon)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


type Style
    = Primary
    | Secondary


{-| A `compact` button with an icon shows only the icon on small screens; the
label stays for screen readers.
-}
type alias Config msg =
    { style : Style
    , label : String
    , icon : Maybe Icon
    , title : Maybe String
    , disabled : Bool
    , compact : Bool
    , onClick : msg
    }


view : Config msg -> Html msg
view config =
    Html.button
        (List.filterMap identity
            [ Just (Attributes.type_ "button")
            , Just (Attributes.class "inline-flex items-center gap-x-1.5 rounded-md px-3 py-1.5 text-sm font-semibold focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-ctp-mauve disabled:cursor-not-allowed")
            , Just (Attributes.class (styleClass config.style))
            , Just (Attributes.disabled config.disabled)
            , Just (Events.onClick config.onClick)
            , Maybe.map Attributes.title config.title
            ]
        )
        [ case config.icon of
            Just icon ->
                Icon.view [ Icon.class "-ml-0.5 size-4" ] icon

            Nothing ->
                Html.text ""
        , Html.span
            [ Attributes.classList [ ( "max-sm:sr-only", config.compact && config.icon /= Nothing ) ] ]
            [ Html.text config.label ]
        ]


styleClass : Style -> String
styleClass style =
    case style of
        Primary ->
            "bg-ctp-mauve text-ctp-base hover:bg-ctp-mauve/85 disabled:bg-ctp-mauve/60"

        Secondary ->
            "bg-ctp-surface0 text-ctp-text hover:bg-ctp-surface1 disabled:opacity-60"


{-| A square button showing only an icon; `label` is read by screen readers
and shown as the tooltip.
-}
iconOnly : { label : String, icon : Icon, onClick : msg } -> Html msg
iconOnly config =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.class "rounded-md p-1.5 text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve"
        , Attributes.title config.label
        , Events.onClick config.onClick
        ]
        [ Html.span [ Attributes.class "sr-only" ] [ Html.text config.label ]
        , Icon.view [ Icon.class "size-5" ] config.icon
        ]
