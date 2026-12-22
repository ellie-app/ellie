module Ellie.Ui.Modal exposing (Config, view)

{-| A dialog over the page, borrowed from super's `Super.Ui.Modal`: a sheet
from the bottom edge on small screens, a centered card from `sm` up. The
`ellie-ui-modal` element (Modal.js) traps focus while open and fires
`close-modal` on Escape or a click on the backdrop.

Pages keep a `modal` field (`type Modal = Closed | ...`) and render
`Modal.view` for the open one.

-}

import Ellie.Ui.Icon as Icon
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Encode as Encode


type alias Config msg =
    { onClose : Maybe msg
    , initialFocusId : Maybe String
    , title : String
    , body : List (Html msg)
    }


view : Config msg -> Html msg
view config =
    Html.node "ellie-ui-modal"
        (List.filterMap identity
            [ Just (Attributes.class "fixed inset-0 z-30")
            , Just (Attributes.attribute "role" "dialog")
            , Just (Attributes.attribute "aria-modal" "true")
            , Just (Attributes.attribute "aria-labelledby" "modal-title")
            , Maybe.map (Events.on "close-modal" << Decode.succeed) config.onClose
            , Maybe.map (Attributes.property "initialFocus" << Encode.string << (++) "#") config.initialFocusId
            ]
        )
        [ Html.div
            [ Attributes.class "fixed inset-0 animate-fade-in bg-ctp-crust/60 backdrop-blur-sm"
            , Attributes.attribute "aria-hidden" "true"
            , Attributes.attribute "data-overlay" ""
            ]
            []
        , Html.div [ Attributes.class "pointer-events-none flex h-full items-end justify-center sm:items-center sm:p-4" ]
            [ Html.div [ Attributes.class "pointer-events-auto relative flex max-h-[calc(100dvh-3rem)] w-full animate-slide-up flex-col overflow-hidden rounded-t-2xl bg-ctp-mantle text-left shadow-xl outline outline-ctp-surface0 sm:max-w-lg sm:animate-fade-up sm:rounded-xl" ]
                [ Html.div [ Attributes.class "flex shrink-0 items-center justify-between border-b border-ctp-surface0 px-5 py-4" ]
                    [ Html.h2 [ Attributes.id "modal-title", Attributes.class "text-base font-semibold text-ctp-text" ]
                        [ Html.text config.title ]
                    , closeButton config.onClose
                    ]
                , Html.div [ Attributes.class "overflow-y-auto overscroll-contain px-5 pt-5 pb-[max(1.25rem,env(safe-area-inset-bottom))]" ] config.body
                ]
            ]
        , Html.node "style" [] [ Html.text "body { overflow: hidden; }" ]
        ]


closeButton : Maybe msg -> Html msg
closeButton maybeOnClose =
    case maybeOnClose of
        Nothing ->
            Html.text ""

        Just onClose ->
            Html.button
                [ Attributes.type_ "button"
                , Attributes.class "-m-2 rounded-md p-2 text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve"
                , Events.onClick onClose
                ]
                [ Html.span [ Attributes.class "sr-only" ] [ Html.text "Close" ]
                , Icon.view [ Icon.class "size-5" ] Icon.x
                ]
