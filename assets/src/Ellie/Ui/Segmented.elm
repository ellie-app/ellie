module Ellie.Ui.Segmented exposing (view)

import Ellie.Ui.Icon as Icon exposing (Icon)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| One choice out of a few, shown side by side as radio buttons. `labelledBy`
is the id of the element naming the group.
-}
view :
    { name : String
    , labelledBy : String
    , options : List { value : a, label : String, icon : Icon }
    , selected : a
    , onSelect : a -> msg
    }
    -> Html msg
view config =
    Html.div
        [ Attributes.attribute "role" "radiogroup"
        , Attributes.attribute "aria-labelledby" config.labelledBy
        , Attributes.class "flex w-full shrink-0 gap-x-1 rounded-lg bg-ctp-base p-1 sm:w-auto outline-1 -outline-offset-1 outline-ctp-surface0"
        ]
        (List.map
            (\option ->
                Html.label [ Attributes.class "flex flex-1 cursor-pointer items-center justify-center gap-x-1.5 rounded-md px-2.5 py-1.5 text-sm sm:py-1 font-medium text-ctp-subtext0 hover:text-ctp-text has-checked:bg-ctp-surface0 has-checked:text-ctp-text has-focus-visible:outline-2 has-focus-visible:outline-ctp-mauve" ]
                    [ Html.input
                        [ Attributes.type_ "radio"
                        , Attributes.name config.name
                        , Attributes.class "sr-only"
                        , Attributes.checked (option.value == config.selected)
                        , Events.onCheck (\_ -> config.onSelect option.value)
                        ]
                        []
                    , Icon.view [ Icon.class "size-4" ] option.icon
                    , Html.text option.label
                    ]
            )
            config.options
        )
