module Ellie.Ui.InlineField exposing (Config, view)

import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode


{-| An empty field shows `placeholder`; `label` names it for screen readers.
-}
type alias Config msg =
    { id : String
    , value : String
    , placeholder : String
    , label : String
    , maxLength : Int
    , onInput : String -> msg
    , onEnter : msg
    }


{-| A heading edited in place. The field is as wide as its text (an invisible
copy of it sizes the grid cell), so what comes after it sits right there.
-}
view : Config msg -> Html msg
view config =
    let
        text =
            "-mx-2 col-start-1 row-start-1 min-w-0 px-2 py-1 text-base font-semibold sm:text-sm"
    in
    Html.div [ Attributes.class "inline-grid min-w-0 max-w-xs" ]
        [ Html.span
            [ Attributes.class (text ++ " invisible truncate whitespace-pre")
            , Attributes.attribute "aria-hidden" "true"
            ]
            [ Html.text
                (if String.isEmpty config.value then
                    config.placeholder

                 else
                    config.value
                )
            ]
        , Html.input
            [ Attributes.id config.id
            , Attributes.type_ "text"
            , Attributes.value config.value

            -- Otherwise the field's default width of 20 characters sets the
            -- cell's minimum.
            , Attributes.size 1
            , Attributes.placeholder config.placeholder
            , Attributes.attribute "aria-label" config.label
            , Attributes.maxlength config.maxLength
            , Attributes.autocomplete False
            , Attributes.spellcheck False
            , Attributes.attribute "enterkeyhint" "done"
            , Events.onInput config.onInput
            , Events.on "keydown"
                (Decode.field "key" Decode.string
                    |> Decode.andThen
                        (\key ->
                            if key == "Enter" then
                                Decode.succeed config.onEnter

                            else
                                Decode.fail "not Enter"
                        )
                )
            , Attributes.class (text ++ " w-[calc(100%+1rem)] truncate rounded-md bg-transparent text-ctp-text placeholder:text-ctp-subtext0 hover:bg-ctp-surface0/60 focus:bg-ctp-base focus:outline-2 focus:-outline-offset-1 focus:outline-ctp-mauve")
            ]
            []
        ]
