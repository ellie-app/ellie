module Ellie.Ui.CopyText exposing (Config, view)

import Ellie.Ui.Icon as Icon
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| `label` names the button, since a page can have several: "Copy the link".
-}
type alias Config msg =
    { text : String
    , label : String
    , copied : Bool
    , onCopy : msg
    }


{-| Text to paste elsewhere, with a button that copies it; just its icon where
space is tight. Clicking the text selects all of it, for copying by hand.
-}
view : Config msg -> Html msg
view config =
    let
        buttonLabel text =
            Html.span [ Attributes.class "@max-sm:sr-only" ] [ Html.text text ]
    in
    Html.div [ Attributes.class "@container flex items-start gap-x-2 rounded-md bg-ctp-mantle p-1.5 pl-3 outline-1 -outline-offset-1 outline-ctp-surface1" ]
        [ Html.code [ Attributes.class "min-w-0 flex-1 py-1 font-mono text-xs/5 wrap-anywhere text-ctp-subtext1 select-all" ]
            [ Html.text config.text ]
        , Html.button
            [ Attributes.type_ "button"

            -- Wide enough for "Copied", so the text doesn't wrap anew.
            , Attributes.class "inline-flex shrink-0 @sm:min-w-18 items-center justify-center gap-x-1 rounded-md px-1.5 py-1.5 text-xs font-medium text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve"
            , Attributes.attribute "aria-label" config.label
            , Events.onClick config.onCopy
            ]
            (if config.copied then
                [ Icon.view [ Icon.class "size-4 shrink-0 text-ctp-green" ] Icon.check, buttonLabel "Copied" ]

             else
                [ Icon.view [ Icon.class "size-4 shrink-0" ] Icon.clipboardDocument, buttonLabel "Copy" ]
            )
        , Html.span [ Attributes.class "sr-only", Attributes.attribute "role" "status" ]
            [ Html.text
                (if config.copied then
                    "Copied"

                 else
                    ""
                )
            ]
        ]
