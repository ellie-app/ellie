module Ellie.Ui.Select exposing (view)

import Ellie.Ui.Icon as Icon
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode


{-| A native select over `options` (value, label); label it with a
`<label for={id}>`. Text is 16px on small screens so iOS doesn't zoom in on
focus.
-}
view : { id : String, options : List ( a, String ), selected : a, onSelect : a -> msg } -> Html msg
view config =
    Html.div [ Attributes.class "grid w-full shrink-0 grid-cols-1 sm:w-auto" ]
        [ Html.select
            [ Attributes.id config.id
            , Attributes.class "col-start-1 row-start-1 appearance-none rounded-md bg-ctp-base py-2 pr-8 pl-3 text-base text-ctp-text sm:py-1.5 sm:text-sm/6 outline-1 -outline-offset-1 outline-ctp-surface1 focus:outline-2 focus:-outline-offset-2 focus:outline-ctp-mauve"
            , Events.on "change" (Decode.andThen (fromIndex config.options) (Decode.at [ "target", "selectedIndex" ] Decode.int))
                |> Attributes.map config.onSelect
            ]
            (List.map
                (\( value, label ) ->
                    Html.option [ Attributes.selected (value == config.selected) ] [ Html.text label ]
                )
                config.options
            )
        , Icon.view [ Icon.class "pointer-events-none col-start-1 row-start-1 mr-2 size-5 self-center justify-self-end text-ctp-overlay1" ] Icon.chevronDown
        ]


fromIndex : List ( a, String ) -> Int -> Decode.Decoder a
fromIndex options index =
    case List.drop index options of
        ( value, _ ) :: _ ->
            Decode.succeed value

        [] ->
            Decode.fail "no option at that index"
