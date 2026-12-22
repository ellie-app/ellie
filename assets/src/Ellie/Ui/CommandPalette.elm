module Ellie.Ui.CommandPalette exposing
    ( Command
    , Config
    , itemId
    , listId
    , search
    , view
    )

{-| Every action in one searchable list, opened with ⌘K. Pages own the query
and the selected index, and find their commands with `search`; the view
shows the results grouped, with each command's shortcut.

Inside `ellie-ui-modal` (Modal.js), so focus stays in the palette and Escape or
a click on the backdrop closes it.

-}

import Ellie.Ui.Icon as Icon exposing (Icon)
import Ellie.Ui.Shortcuts as Shortcuts exposing (Platform, Shortcut)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Encode as Encode


type alias Command msg =
    { group : String
    , label : String
    , icon : Icon
    , shortcut : Maybe Shortcut
    , keywords : List String
    , onRun : msg
    }


type alias Config msg =
    { query : String
    , selected : Int
    , results : List (Command msg)
    , platform : Platform
    , onQuery : String -> msg
    , onSelect : Int -> msg
    , onMove : Int -> msg
    , onRun : msg -> msg
    , onClose : msg
    }


{-| The commands with every word of the query in their label, then those that
need their group or keywords for it.
-}
search : String -> List (Command msg) -> List (Command msg)
search query commands =
    let
        words =
            String.words (String.toLower query)

        matches text =
            List.all (\word -> String.contains word (String.toLower text)) words

        ( byLabel, others ) =
            List.partition (\command -> matches command.label) commands
    in
    byLabel
        ++ List.filter (\command -> matches (String.join " " (command.label :: command.group :: command.keywords))) others


searchId : String
searchId =
    "command-search"


listId : String
listId =
    "command-list"


itemId : Int -> String
itemId index =
    "command-" ++ String.fromInt index


view : Config msg -> Html msg
view config =
    Html.node "ellie-ui-modal"
        [ Attributes.class "fixed inset-0 z-30"
        , Attributes.attribute "role" "dialog"
        , Attributes.attribute "aria-modal" "true"
        , Attributes.attribute "aria-label" "Command palette"
        , Attributes.property "initialFocus" (Encode.string ("#" ++ searchId))
        , Events.on "close-modal" (Decode.succeed config.onClose)
        ]
        [ Html.div
            [ Attributes.class "fixed inset-0 animate-fade-in bg-ctp-crust/60 backdrop-blur-sm"
            , Attributes.attribute "aria-hidden" "true"
            , Attributes.attribute "data-overlay" ""
            ]
            []
        , Html.div [ Attributes.class "pointer-events-none fixed inset-0 overflow-y-auto p-4 sm:p-6 md:p-20" ]
            [ Html.div [ Attributes.class "pointer-events-auto mx-auto max-w-xl animate-fade-up overflow-hidden rounded-xl bg-ctp-mantle shadow-2xl outline outline-ctp-surface0" ]
                [ viewSearch config
                , if List.isEmpty config.results then
                    viewNoResults config.query

                  else
                    viewResults config
                , viewFooter config.platform
                ]
            ]
        , Html.node "style" [] [ Html.text "body { overflow: hidden; }" ]
        ]


viewSearch : Config msg -> Html msg
viewSearch config =
    Html.div [ Attributes.class "grid grid-cols-1 border-b border-ctp-surface0" ]
        [ Html.input
            [ Attributes.id searchId
            , Attributes.type_ "text"
            , Attributes.value config.query
            , Attributes.placeholder "Search commands…"
            , Attributes.autocomplete False
            , Attributes.spellcheck False
            , Attributes.attribute "role" "combobox"
            , Attributes.attribute "aria-expanded" "true"
            , Attributes.attribute "aria-controls" listId
            , Attributes.attribute "aria-activedescendant"
                (if List.isEmpty config.results then
                    ""

                 else
                    itemId config.selected
                )
            , Events.onInput config.onQuery
            , Events.preventDefaultOn "keydown" (Decode.andThen (onKey config) (Decode.field "key" Decode.string))
            , Attributes.class "col-start-1 row-start-1 h-12 w-full bg-transparent pr-4 pl-11 text-base text-ctp-text outline-hidden placeholder:text-ctp-overlay1 sm:text-sm"
            ]
            []
        , Icon.view [ Icon.class "pointer-events-none col-start-1 row-start-1 ml-4 size-5 self-center text-ctp-overlay1" ] Icon.magnifyingGlass
        ]


{-| Arrows move the selection, Enter runs it; Escape is the modal's.
-}
onKey : Config msg -> String -> Decode.Decoder ( msg, Bool )
onKey config key =
    case key of
        "ArrowDown" ->
            Decode.succeed ( config.onMove 1, True )

        "ArrowUp" ->
            Decode.succeed ( config.onMove -1, True )

        "Enter" ->
            case List.drop config.selected config.results of
                command :: _ ->
                    Decode.succeed ( config.onRun command.onRun, True )

                [] ->
                    Decode.fail "nothing to run"

        _ ->
            Decode.fail "not a palette key"


viewResults : Config msg -> Html msg
viewResults config =
    Html.div
        [ Attributes.id listId
        , Attributes.attribute "role" "listbox"
        , Attributes.class "max-h-[min(24rem,60dvh)] scroll-py-2 overflow-y-auto overscroll-contain p-2"
        ]
        (viewGroups config)


{-| Consecutive commands of one group share its heading.
-}
viewGroups : Config msg -> List (Html msg)
viewGroups config =
    let
        step ( index, command ) ( previousGroup, items ) =
            ( Just command.group
            , if previousGroup == Just command.group then
                viewCommand config index command :: items

              else
                viewCommand config index command :: viewHeading command.group :: items
            )
    in
    List.indexedMap Tuple.pair config.results
        |> List.foldl step ( Nothing, [] )
        |> Tuple.second
        |> List.reverse
        |> List.concat


viewHeading : String -> List (Html msg)
viewHeading group =
    [ Html.h2 [ Attributes.class "mt-2 mb-1 px-3 text-xs font-semibold text-ctp-overlay1 first:mt-0" ] [ Html.text group ] ]


viewCommand : Config msg -> Int -> Command msg -> List (Html msg)
viewCommand config index command =
    let
        isSelected =
            index == config.selected
    in
    [ Html.div
        [ Attributes.id (itemId index)
        , Attributes.attribute "role" "option"
        , Attributes.attribute "aria-selected"
            (if isSelected then
                "true"

             else
                "false"
            )
        , Attributes.class "group flex cursor-pointer items-center rounded-md px-3 py-2 text-sm text-ctp-subtext1 select-none aria-selected:bg-ctp-surface0 aria-selected:text-ctp-text"
        , Events.on "mousemove"
            (if isSelected then
                Decode.fail "already selected"

             else
                Decode.succeed (config.onSelect index)
            )
        , Events.onClick (config.onRun command.onRun)
        ]
        [ Icon.view [ Icon.class "size-5 flex-none text-ctp-overlay1 group-aria-selected:text-ctp-mauve" ] command.icon
        , Html.span [ Attributes.class "ml-3 flex-auto truncate" ] [ Html.text command.label ]
        , case command.shortcut of
            Just shortcut ->
                viewKeys config.platform shortcut

            Nothing ->
                Html.text ""
        ]
    ]


{-| Only where there's likely a keyboard.
-}
viewKeys : Platform -> Shortcut -> Html msg
viewKeys platform shortcut =
    Html.span [ Attributes.class "ml-3 hidden flex-none gap-x-1 pointer-fine:flex", Attributes.attribute "aria-hidden" "true" ]
        (List.map
            (\key ->
                Html.kbd [ Attributes.class "min-w-5 rounded border border-ctp-surface1 px-1 text-center font-sans text-xs text-ctp-subtext0" ]
                    [ Html.text key ]
            )
            (Shortcuts.keys platform shortcut)
        )


viewNoResults : String -> Html msg
viewNoResults query =
    Html.div [ Attributes.class "px-6 py-14 text-center sm:px-14" ]
        [ Icon.view [ Icon.class "mx-auto size-6 text-ctp-overlay0" ] Icon.commandLine
        , Html.p [ Attributes.class "mt-4 text-sm text-ctp-subtext1" ]
            [ Html.text ("No command matches “" ++ String.trim query ++ "”.") ]
        ]


{-| Touch screens have no arrow keys to show.
-}
viewFooter : Platform -> Html msg
viewFooter platform =
    let
        hint keys label =
            Html.span [ Attributes.class "flex items-center gap-x-1" ]
                (List.map
                    (\key ->
                        Html.kbd [ Attributes.class "min-w-5 rounded border border-ctp-surface1 px-1 text-center font-sans text-ctp-subtext0" ] [ Html.text key ]
                    )
                    keys
                    ++ [ Html.text label ]
                )
    in
    Html.div [ Attributes.class "hidden items-center gap-x-4 border-t border-ctp-surface0 px-4 py-2.5 text-xs text-ctp-overlay1 pointer-fine:flex" ]
        [ hint [ "↑", "↓" ] "to move"
        , hint
            [ if platform == Shortcuts.Mac then
                "↵"

              else
                "Enter"
            ]
            "to run"
        , hint [ "esc" ] "to close"
        ]
