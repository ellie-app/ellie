module Ellie.Ui.CommandPalette exposing
    ( Command
    , Config
    , Msg
    , State
    , init
    , update
    , view
    )

{-| Every action in one searchable list, opened with ⌘K. Pages have the
commands and run them; the palette finds and selects them.

Inside `ellie-ui-modal` (Modal.js), so focus stays in the palette and Escape or
a click on the backdrop closes it.

-}

import Browser.Dom as Dom
import Ellie.Ui.Icon as Icon exposing (Icon)
import Ellie.Ui.Shortcuts as Shortcuts exposing (Platform, Shortcut)
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode
import Json.Encode as Encode
import Task


type alias Command msg =
    { group : String
    , label : String
    , icon : Icon
    , shortcut : Maybe Shortcut
    , keywords : List String
    , onRun : msg
    }


{-| Every command the page has right now, in the order to list them.
-}
type alias Config msg =
    { commands : List (Command msg)
    , platform : Platform
    , onChange : Msg -> msg
    , onRun : msg -> msg
    , onClose : msg
    }


{-| `selected` indexes the commands that match `query`.
-}
type State
    = State { query : String, selected : Int }


init : State
init =
    State { query = "", selected = 0 }


type Msg
    = ChangedQuery String
    | MovedSelection Int
    | HoveredCommand Int
    | Scrolled


{-| `commands` as given to `view`.
-}
update : List (Command msg) -> Msg -> State -> ( State, Cmd Msg )
update commands msg (State state) =
    case msg of
        ChangedQuery query ->
            ( State { query = query, selected = 0 }, scrollTo 0 )

        MovedSelection delta ->
            let
                count =
                    List.length (search state.query commands)

                selected =
                    if count == 0 then
                        0

                    else
                        modBy count (state.selected + delta)
            in
            ( State { state | selected = selected }, scrollTo selected )

        HoveredCommand index ->
            ( State { state | selected = index }, Cmd.none )

        Scrolled ->
            ( State state, Cmd.none )


{-| Keeps the selected command in view when the arrows move past the edge of
the list.
-}
scrollTo : Int -> Cmd Msg
scrollTo index =
    Task.map3
        (\item list viewport ->
            let
                top =
                    item.element.y - list.element.y + viewport.viewport.y

                bottom =
                    top + item.element.height

                padding =
                    8
            in
            if top < viewport.viewport.y + padding then
                Just (top - padding)

            else if bottom > viewport.viewport.y + viewport.viewport.height - padding then
                Just (bottom + padding - viewport.viewport.height)

            else
                Nothing
        )
        (Dom.getElement (itemId index))
        (Dom.getElement listId)
        (Dom.getViewportOf listId)
        |> Task.andThen
            (\scrollTop ->
                case scrollTop of
                    Just y ->
                        Dom.setViewportOf listId 0 y

                    Nothing ->
                        Task.succeed ()
            )
        |> Task.attempt (\_ -> Scrolled)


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


view : Config msg -> State -> Html msg
view config (State state) =
    let
        results =
            search state.query config.commands
    in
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
                [ viewSearch config results state
                , if List.isEmpty results then
                    viewNoResults state.query

                  else
                    viewResults config results state.selected
                , viewFooter config.platform
                ]
            ]
        , Html.node "style" [] [ Html.text "body { overflow: hidden; }" ]
        ]


viewSearch : Config msg -> List (Command msg) -> { query : String, selected : Int } -> Html msg
viewSearch config results { query, selected } =
    Html.div [ Attributes.class "grid grid-cols-1 border-b border-ctp-surface0" ]
        [ Html.input
            [ Attributes.id searchId
            , Attributes.type_ "text"
            , Attributes.value query
            , Attributes.placeholder "Search commands…"
            , Attributes.autocomplete False
            , Attributes.spellcheck False
            , Attributes.attribute "role" "combobox"
            , Attributes.attribute "aria-expanded" "true"
            , Attributes.attribute "aria-controls" listId
            , Attributes.attribute "aria-activedescendant"
                (if List.isEmpty results then
                    ""

                 else
                    itemId selected
                )
            , Events.onInput (ChangedQuery >> config.onChange)
            , Events.preventDefaultOn "keydown" (Decode.andThen (onKey config (List.head (List.drop selected results))) (Decode.field "key" Decode.string))
            , Attributes.class "col-start-1 row-start-1 h-12 w-full bg-transparent pr-4 pl-11 text-base text-ctp-text outline-hidden placeholder:text-ctp-overlay1 sm:text-sm"
            ]
            []
        , Icon.view [ Icon.class "pointer-events-none col-start-1 row-start-1 ml-4 size-5 self-center text-ctp-overlay1" ] Icon.magnifyingGlass
        ]


{-| Arrows move the selection, Enter runs it; Escape is the modal's.
-}
onKey : Config msg -> Maybe (Command msg) -> String -> Decode.Decoder ( msg, Bool )
onKey config selected key =
    case key of
        "ArrowDown" ->
            Decode.succeed ( config.onChange (MovedSelection 1), True )

        "ArrowUp" ->
            Decode.succeed ( config.onChange (MovedSelection -1), True )

        "Enter" ->
            case selected of
                Just command ->
                    Decode.succeed ( config.onRun command.onRun, True )

                Nothing ->
                    Decode.fail "nothing to run"

        _ ->
            Decode.fail "not a palette key"


viewResults : Config msg -> List (Command msg) -> Int -> Html msg
viewResults config results selected =
    Html.div
        [ Attributes.id listId
        , Attributes.attribute "role" "listbox"
        , Attributes.class "max-h-[min(24rem,60dvh)] scroll-py-2 overflow-y-auto overscroll-contain p-2"
        ]
        (viewGroups config results selected)


{-| Consecutive commands of one group share its heading.
-}
viewGroups : Config msg -> List (Command msg) -> Int -> List (Html msg)
viewGroups config results selected =
    let
        step ( index, command ) ( previousGroup, items ) =
            ( Just command.group
            , if previousGroup == Just command.group then
                viewCommand config (index == selected) index command :: items

              else
                viewCommand config (index == selected) index command :: viewHeading command.group :: items
            )
    in
    List.indexedMap Tuple.pair results
        |> List.foldl step ( Nothing, [] )
        |> Tuple.second
        |> List.reverse
        |> List.concat


viewHeading : String -> List (Html msg)
viewHeading group =
    [ Html.h2 [ Attributes.class "mt-2 mb-1 px-3 text-xs font-semibold text-ctp-overlay1 first:mt-0" ] [ Html.text group ] ]


viewCommand : Config msg -> Bool -> Int -> Command msg -> List (Html msg)
viewCommand config isSelected index command =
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
                Decode.succeed (config.onChange (HoveredCommand index))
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
        (Shortcuts.viewKeys platform shortcut)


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
                (List.map Shortcuts.viewKey keys ++ [ Html.text label ])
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
