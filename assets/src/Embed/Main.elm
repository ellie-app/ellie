module Embed.Main exposing (main)

{-| The embed page: one project, read only, with its output a click away.
`/embed/:id` loads a saved revision; `/embed` shows the project open in the
editor on this browser (its draft in localStorage, see index.js).

Running compiles in the browser, which first downloads the compiler (about
2 MB), so it waits for a click.

-}

import Browser
import Ellie.Compiler as Compiler
import Ellie.Draft as Draft exposing (Draft)
import Ellie.Report exposing (Report)
import Ellie.Revision as Revision exposing (Revision)
import Ellie.Ui.Button as Button
import Ellie.Ui.CodeEditor as CodeEditor
import Ellie.Ui.Errors as Errors
import Ellie.Ui.Icon as Icon exposing (Icon)
import Ellie.Ui.Logo as Logo
import Ellie.Ui.Output as Output
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Html.Keyed
import Http
import Json.Decode as Decode
import Json.Decode.Pipeline as Decode


main : Program Decode.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- STATE


type Model
    = Loading Panel
    | Unavailable Problem
    | Embedding State


type Problem
    = NoDraft
    | NotFound
    | LoadFailed


{-| The draft has no `revision`.
-}
type alias State =
    { project : Draft
    , revision : Maybe Revision
    , panel : Panel
    , run : Run
    , runs : Int
    , debugger : Debugger
    , jump : Maybe CodeEditor.Jump
    }


type Panel
    = ElmPanel
    | HtmlPanel
    | OutputPanel


{-| `Downloading` is for packages, before `Compiling`. `Ran` keeps the compiled
program; `runs` keys its frame, so Reload starts it again.
-}
type Run
    = NotRun
    | Downloading
    | Compiling
    | Ran String
    | Failed Report
    | Crashed String


type Debugger
    = NoDebugger
    | ShowingProgram
    | ShowingDebugger



-- INITIAL STATE


type alias Flags =
    { draft : Maybe Draft
    , path : String
    , panel : Panel
    }


init : Decode.Value -> ( Model, Cmd Msg )
init value =
    case Decode.decodeValue flagsDecoder value of
        Ok flags ->
            case String.split "/" flags.path of
                [ "", "embed", id ] ->
                    if String.isEmpty id then
                        ( embedDraft flags, Cmd.none )

                    else
                        ( Loading flags.panel, Revision.get id GotRevision )

                _ ->
                    ( embedDraft flags, Cmd.none )

        Err _ ->
            ( Unavailable NoDraft, Cmd.none )


embedDraft : Flags -> Model
embedDraft flags =
    case flags.draft of
        Just draft ->
            Embedding (start flags.panel Nothing draft)

        Nothing ->
            Unavailable NoDraft


start : Panel -> Maybe Revision -> Draft -> State
start panel revision project =
    { project = project
    , revision = revision
    , panel = panel
    , run = NotRun
    , runs = 0
    , debugger = NoDebugger
    , jump = Nothing
    }


{-| `?panel=elm|html|output`, which embeds have always taken; Elm otherwise.
-}
flagsDecoder : Decode.Decoder Flags
flagsDecoder =
    Decode.succeed Flags
        |> Decode.required "draft" (Decode.nullable Draft.decoder)
        |> Decode.required "path" Decode.string
        |> Decode.required "panel"
            (Decode.nullable Decode.string
                |> Decode.map
                    (\panel ->
                        case panel of
                            Just "html" ->
                                HtmlPanel

                            Just "output" ->
                                OutputPanel

                            _ ->
                                ElmPanel
                    )
            )



-- UPDATE


type Msg
    = GotRevision (Result Http.Error Revision)
    | ClickedPanel Panel
    | ClickedRun
    | GotOutcome Compiler.Outcome
    | ClickedReload
    | DetectedDebugger
    | ClickedDebugger Bool
    | ClickedProblem { line : Int, column : Int }
    | ProgramLogged Output.Log
    | ProgramThrew String


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case model of
        Loading panel ->
            case msg of
                GotRevision (Ok revision) ->
                    ( Embedding (start panel (Just revision) revision.project), Cmd.none )

                GotRevision (Err (Http.BadStatus 404)) ->
                    ( Unavailable NotFound, Cmd.none )

                GotRevision (Err _) ->
                    ( Unavailable LoadFailed, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        Unavailable _ ->
            ( model, Cmd.none )

        Embedding state ->
            Tuple.mapFirst Embedding (updateState msg state)


updateState : Msg -> State -> ( State, Cmd Msg )
updateState msg state =
    case msg of
        GotRevision _ ->
            ( state, Cmd.none )

        ClickedPanel panel ->
            ( { state | panel = panel }, Cmd.none )

        ClickedRun ->
            ( { state | run = Compiling }
            , Compiler.compile
                { elm = state.project.elm
                , packages = state.project.packages
                , elmJson = Maybe.map .elmJson state.revision
                }
            )

        GotOutcome outcome ->
            ( { state
                | run =
                    case outcome of
                        Compiler.Ready _ ->
                            state.run

                        Compiler.Downloading ->
                            Downloading

                        Compiler.Project _ ->
                            Compiling

                        Compiler.Compiled { js } ->
                            Ran js

                        Compiler.Failed report ->
                            Failed report

                        Compiler.Crashed message ->
                            Crashed message
              }
            , Cmd.none
            )

        ClickedReload ->
            ( { state | runs = state.runs + 1, debugger = NoDebugger }, Cmd.none )

        DetectedDebugger ->
            ( { state
                | debugger =
                    if state.debugger == NoDebugger then
                        ShowingProgram

                    else
                        state.debugger
              }
            , Cmd.none
            )

        ClickedDebugger show ->
            ( { state
                | debugger =
                    if show then
                        ShowingDebugger

                    else
                        ShowingProgram
              }
            , Cmd.none
            )

        ClickedProblem { line, column } ->
            ( { state
                | panel = ElmPanel
                , jump =
                    Just
                        { line = line
                        , column = column
                        , id = Maybe.withDefault 0 (Maybe.map .id state.jump) + 1
                        }
              }
            , Cmd.none
            )

        ProgramLogged _ ->
            ( state, Cmd.none )

        ProgramThrew _ ->
            ( state, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Embedding { run } ->
            if run == Downloading || run == Compiling then
                Compiler.onOutcome GotOutcome

            else
                Sub.none

        _ ->
            Sub.none



-- VIEW


view : Model -> Html Msg
view model =
    Html.main_ [ Attributes.class "flex h-full flex-col bg-ctp-base text-ctp-text" ] <|
        case model of
            Loading _ ->
                [ viewCentered [ Logo.view "h-8 w-auto", Html.p [ Attributes.class "text-sm text-ctp-subtext0" ] [ Html.text "Loading…" ] ] ]

            Unavailable problem ->
                [ viewUnavailable problem ]

            Embedding state ->
                [ viewHeader state
                , Html.div [ Attributes.class "relative min-h-0 flex-1" ]
                    [ viewOutput state
                    , viewCode state
                    ]
                ]


viewHeader : State -> Html Msg
viewHeader state =
    Html.header [ Attributes.class "flex h-10 shrink-0 items-center gap-x-3 border-b border-ctp-surface0 bg-ctp-mantle px-1.5" ]
        [ Html.nav [ Attributes.class "flex items-center gap-x-1", Attributes.attribute "role" "tablist" ]
            [ viewTab state.panel ElmPanel Icon.elm "Elm"
            , viewTab state.panel HtmlPanel Icon.codeBracket "HTML"
            , viewTab state.panel OutputPanel Icon.computerDesktop "Output"
            ]
        , viewTitle state.project.title
        , viewEditLink (Maybe.map .id state.revision)
        ]


{-| Beside the edit link, with a bar between them, both as in the editor's
navbar. Narrow embeds have no room for it.
-}
viewTitle : String -> Html msg
viewTitle title =
    if String.isEmpty (String.trim title) then
        Html.text ""

    else
        -- The edit link's own padding makes up the rest of the gap after the bar.
        Html.div [ Attributes.class "-mr-2 hidden min-w-0 flex-1 items-center justify-end gap-x-3 pl-4 min-[480px]:flex" ]
            [ Html.span [ Attributes.class "truncate text-sm font-semibold text-ctp-text" ] [ Html.text title ]
            , Html.div [ Attributes.class "h-5 w-px shrink-0 bg-ctp-surface0", Attributes.attribute "aria-hidden" "true" ] []
            ]


viewTab : Panel -> Panel -> Icon -> String -> Html Msg
viewTab current panel icon label =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.attribute "role" "tab"
        , Attributes.attribute "aria-selected"
            (if current == panel then
                "true"

             else
                "false"
            )
        , Attributes.class "flex shrink-0 items-center gap-x-1.5 rounded-md px-2 py-1 text-sm font-medium text-ctp-subtext0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve aria-selected:bg-ctp-surface0 aria-selected:text-ctp-text"
        , Events.onClick (ClickedPanel panel)
        ]
        [ Icon.view [ Icon.class "hidden size-4 shrink-0 min-[400px]:block" ] icon
        , Html.text label
        ]


{-| A saved revision opens at its own address; the draft at `/new`.
-}
viewEditLink : Maybe String -> Html msg
viewEditLink revision =
    Html.a
        [ Attributes.href ("/" ++ Maybe.withDefault "new" revision)
        , Attributes.target "_blank"
        , Attributes.rel "noopener"
        , Attributes.class "ml-auto flex shrink-0 items-center gap-x-1.5 rounded-md px-2 py-1 text-sm font-medium text-ctp-subtext0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve"
        ]
        [ Html.text "Edit"
        , Html.span [ Attributes.class "hidden items-center gap-x-1.5 min-[360px]:flex" ]
            [ Html.text "on", Logo.view "h-4 w-auto" ]
        ]


{-| Above the output, which keeps running underneath.
-}
viewCode : State -> Html Msg
viewCode state =
    let
        -- One editor per panel, so each keeps its own scroll and cursor.
        editor mode value jump =
            Html.Keyed.node "div"
                [ Attributes.class "absolute inset-0 z-10 bg-ctp-base" ]
                [ ( panelKey state.panel
                  , CodeEditor.view
                        { value = value
                        , mode = mode
                        , problems = []
                        , fontSize = 14
                        , vimMode = False
                        , lineWrapping = False
                        , onChange = Nothing
                        , onSymbol = Nothing
                        , jump = jump
                        }
                  )
                ]
    in
    case state.panel of
        ElmPanel ->
            editor CodeEditor.Elm state.project.elm state.jump

        HtmlPanel ->
            editor CodeEditor.Html state.project.html Nothing

        OutputPanel ->
            Html.text ""


panelKey : Panel -> String
panelKey panel =
    case panel of
        ElmPanel ->
            "elm"

        HtmlPanel ->
            "html"

        OutputPanel ->
            "output"


viewOutput : State -> Html Msg
viewOutput state =
    case state.run of
        NotRun ->
            viewCentered
                [ Button.view
                    { style = Button.Primary
                    , label = "Run"
                    , icon = Just Icon.play
                    , title = Nothing
                    , disabled = False
                    , compact = False
                    , onClick = ClickedRun
                    }
                , Html.p [ Attributes.class "text-xs text-ctp-subtext0" ]
                    [ Html.text "Compiles in your browser" ]
                ]

        Downloading ->
            viewWaiting "Downloading packages…"

        Compiling ->
            viewWaiting "Compiling…"

        Ran js ->
            Html.div [ Attributes.class "absolute inset-0 flex flex-col" ]
                [ Html.Keyed.node "div"
                    [ Attributes.class "min-h-0 flex-1" ]
                    [ ( String.fromInt state.runs
                      , Output.view
                            { html = state.project.html
                            , elmSource = Just js
                            , showDebugger = state.debugger == ShowingDebugger
                            , onLog = ProgramLogged
                            , onRuntimeException = ProgramThrew
                            , onCanDebug = DetectedDebugger
                            }
                      )
                    ]
                , viewControls state.debugger
                ]

        Failed report ->
            Html.div [ Attributes.class "absolute inset-0 overflow-auto overscroll-contain" ]
                [ Errors.view { onJump = Just ClickedProblem } report ]

        Crashed message ->
            Html.div [ Attributes.class "absolute inset-0 overflow-auto overscroll-contain" ]
                [ Errors.viewCrash message ]


viewControls : Debugger -> Html Msg
viewControls debugger =
    let
        button label icon onClick =
            Button.view
                { style = Button.Secondary
                , label = label
                , icon = Just icon
                , title = Nothing
                , disabled = False
                , compact = False
                , onClick = onClick
                }
    in
    Html.div [ Attributes.class "flex h-11 shrink-0 items-center gap-x-2 border-t border-ctp-surface0 bg-ctp-mantle px-2" ]
        [ button "Reload" Icon.arrowPath ClickedReload
        , case debugger of
            NoDebugger ->
                Html.text ""

            ShowingProgram ->
                button "Debugger" Icon.bugAnt (ClickedDebugger True)

            ShowingDebugger ->
                button "Program" Icon.computerDesktop (ClickedDebugger False)
        ]


viewWaiting : String -> Html msg
viewWaiting label =
    viewCentered
        [ Html.p [ Attributes.class "flex items-center gap-x-2 text-sm text-ctp-subtext0" ]
            [ Icon.view [ Icon.class "size-4 text-ctp-mauve" ] Icon.spinner
            , Html.text label
            ]
        ]


viewCentered : List (Html msg) -> Html msg
viewCentered =
    Html.div [ Attributes.class "absolute inset-0 flex flex-col items-center justify-center gap-y-3 p-6 text-center" ]


viewUnavailable : Problem -> Html msg
viewUnavailable problem =
    viewCentered
        [ Logo.view "h-8 w-auto"
        , Html.p [ Attributes.class "max-w-sm text-sm text-ctp-subtext0" ]
            [ Html.text <|
                case problem of
                    NoDraft ->
                        "Nothing to embed yet. Start a project in the editor and it shows up here."

                    NotFound ->
                        "There is no saved project at this address."

                    LoadFailed ->
                        "The project couldn’t be loaded. Reload the page to try again."
            ]
        , Html.a
            [ Attributes.href "/new"
            , Attributes.target "_blank"
            , Attributes.rel "noopener"
            , Attributes.class "text-sm font-medium text-ctp-mauve hover:underline"
            ]
            [ Html.text "Open the editor" ]
        ]
