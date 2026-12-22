module Ellie.Ui.Toggle exposing (view)

import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| A switch; label it with a `<label for={id}>`.
-}
view : { id : String, checked : Bool, onToggle : Bool -> msg } -> Html msg
view config =
    Html.div [ Attributes.class "group relative inline-flex w-11 shrink-0 rounded-full bg-ctp-surface1 p-0.5 outline-offset-2 outline-ctp-mauve transition-colors duration-200 ease-in-out has-checked:bg-ctp-mauve has-focus-visible:outline-2" ]
        [ Html.span [ Attributes.class "size-5 rounded-full bg-ctp-base shadow-xs transition-transform duration-200 ease-in-out group-has-checked:translate-x-5" ] []
        , Html.input
            [ Attributes.id config.id
            , Attributes.type_ "checkbox"
            , Attributes.checked config.checked
            , Attributes.class "absolute inset-0 size-full cursor-pointer appearance-none focus:outline-hidden"
            , Events.onCheck config.onToggle
            ]
            []
        ]
