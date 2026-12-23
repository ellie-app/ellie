module Ellie.Ui.Logs exposing (Config, view)

import Ellie.Ui.Button as Button
import Ellie.Ui.EmptyState as EmptyState
import Ellie.Ui.Icon as Icon
import Ellie.Ui.Output as Output
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| `filter` is what's typed in the filter field; `logs` are all of them,
newest first.
-}
type alias Config msg =
    { logs : List Output.Log
    , filter : String
    , onFilter : String -> msg
    , onClear : msg
    }


{-| `Debug.log` calls and runtime exceptions, filtered by label.
-}
view : Config msg -> Html msg
view { logs, filter, onFilter, onClear } =
    let
        needle =
            String.toLower (String.trim filter)

        shown =
            if String.isEmpty needle then
                logs

            else
                List.filter (\log -> String.contains needle (String.toLower log.label)) logs
    in
    Html.div [ Attributes.class "flex h-full flex-col" ]
        [ Html.div [ Attributes.class "flex shrink-0 items-center gap-x-2 border-b border-ctp-surface0 p-2" ]
            [ Html.div [ Attributes.class "grid min-w-0 flex-1 grid-cols-1" ]
                [ Html.input
                    [ Attributes.type_ "search"
                    , Attributes.placeholder "Filter by label"
                    , Attributes.attribute "aria-label" "Filter logs by label"
                    , Attributes.value filter
                    , Events.onInput onFilter
                    , Attributes.class "col-start-1 row-start-1 block w-full rounded-md bg-ctp-mantle py-1.5 pr-3 pl-8 text-base text-ctp-text outline-1 -outline-offset-1 outline-ctp-surface1 placeholder:text-ctp-overlay1 focus:outline-2 focus:-outline-offset-2 focus:outline-ctp-mauve sm:text-sm/6"
                    ]
                    []
                , Icon.view [ Icon.class "pointer-events-none col-start-1 row-start-1 ml-2.5 size-4 self-center text-ctp-overlay1" ] Icon.magnifyingGlass
                ]
            , Button.view
                { style = Button.Secondary
                , label = "Clear"
                , icon = Nothing
                , title = Just "Clear the logs"
                , compact = False
                , disabled = List.isEmpty logs
                , onClick = onClear
                }
            ]
        , if List.isEmpty logs then
            EmptyState.view
                { icon = Icon.commandLine
                , title = "No logs yet"
                , description = "Debug.log calls show up here while the program runs."
                }

          else if List.isEmpty shown then
            EmptyState.view
                { icon = Icon.commandLine
                , title = "No logs match"
                , description = "Try another label."
                }

          else
            Html.ol [ Attributes.class "min-h-0 flex-1 divide-y divide-ctp-surface0/60 overflow-auto overscroll-contain font-mono text-xs" ]
                (List.map viewLog shown)
        ]


viewLog : Output.Log -> Html msg
viewLog log =
    Html.li [ Attributes.class "flex gap-x-3 px-3 py-1.5" ]
        [ Html.span [ Attributes.class "shrink-0 text-ctp-lavender" ] [ Html.text log.label ]
        , Html.span [ Attributes.class "break-all text-ctp-subtext1" ] [ Html.text log.body ]
        ]
