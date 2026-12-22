module App.Page.Editor exposing
    ( Model
    , Msg
    , init
    , route
    , subscriptions
    , update
    , view
    )

{-| One Elm module and one HTML page, compiled in the browser, and saved as a
revision on the server.
-}

import App.Route as Route exposing (Route)
import Browser.Dom as Dom
import Browser.Events as Events
import Browser.Navigation as Nav
import Dict
import Ellie.Clipboard as Clipboard
import Ellie.Compiler as Compiler
import Ellie.Draft as Draft exposing (Draft)
import Ellie.Formatter as Formatter
import Ellie.Package as Package exposing (Package)
import Ellie.PackageCatalog as PackageCatalog exposing (Catalog)
import Ellie.Report as Report exposing (Report)
import Ellie.Revision as Revision exposing (Revision)
import Ellie.Settings as Settings exposing (Settings)
import Ellie.Source as Source
import Ellie.Ui.Badge as Badge
import Ellie.Ui.Button as Button
import Ellie.Ui.CodeEditor as CodeEditor
import Ellie.Ui.CommandPalette as CommandPalette
import Ellie.Ui.CopyText as CopyText
import Ellie.Ui.Errors as Errors
import Ellie.Ui.Icon as Icon exposing (Icon)
import Ellie.Ui.Modal as Modal
import Ellie.Ui.Output as Output
import Ellie.Ui.Segmented as Segmented
import Ellie.Ui.Select as Select
import Ellie.Ui.Shortcuts as Shortcuts exposing (Platform, Shortcut)
import Ellie.Ui.SplitPane as SplitPane
import Ellie.Ui.Toggle as Toggle
import Ellie.Zip as Zip
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events
import Html.Keyed
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Process
import Task



-- STATE


{-| `runs` keys the program's frame, so every compile starts it again. A `held`
program waits for one: it never finished starting the last time this project
was open, so starting it now would probably freeze the page again.
-}
type alias Model =
    { navKey : Nav.Key
    , origin : String
    , revision : Maybe Revision
    , elmJson : Maybe String
    , saving : Saving
    , downloading : Downloading
    , pendingCompiles : Int
    , copied : Maybe Copyable
    , title : String
    , elmCode : String
    , packages : List Package
    , available : List Compiler.Available
    , symbol : Maybe CodeEditor.Symbol
    , catalog : CatalogState
    , htmlCode : String
    , status : Status
    , requestedHtml : String
    , compiled : Maybe { js : String, html : String }
    , runs : Int
    , held : Bool
    , logs : List Output.Log
    , logFilter : String
    , workbenchRatio : Float
    , editorsRatio : Float
    , formatting : Formatting
    , settings : Settings
    , platform : Platform
    , modal : Modal
    , layout : Layout
    , expanded : Section
    , collapsedEditor : Maybe Editor
    , outputMaximized : Bool
    , outputTab : OutputTab
    , canDebug : Bool
    }


type Status
    = Compiling
    | Compiled Float
    | Failed Report
    | Crashed String


{-| A revision is saved with the elm.json the compiler built for the project's
packages. If the last one was for other packages, saving compiles first and
waits for it.
-}
type Saving
    = NotSaving
    | AwaitingElmJson
    | Posting
    | SaveFailed String


{-| The zip has the elm.json in it too, and waits for it like saving does.
-}
type Downloading
    = NotDownloading
    | DownloadAwaitingElmJson
    | DownloadFailed String


{-| What the saved revision offers to paste elsewhere. The model keeps the one
copied a moment ago, so its button can say so.
-}
type Copyable
    = Link
    | EmbedCode


type Modal
    = Closed
    | SettingsModal
    | CommandPalette Palette
    | PackagesModal PackagesDialog


{-| `removed` lists what was removed while the dialog is open, so each can be
put back.
-}
type alias PackagesDialog =
    { query : String
    , removed : List Package
    }


{-| package.elm-lang.org's package list, fetched the first time the packages
dialog opens.
-}
type CatalogState
    = CatalogNotLoaded
    | CatalogLoading
    | CatalogLoaded Catalog
    | CatalogFailed


{-| `selected` indexes the commands that match `query`.
-}
type alias Palette =
    { query : String
    , selected : Int
    }


{-| Only the Elm code is formatted. A run remembers the source it was given, so
its result is dropped if the code changed meanwhile.
-}
type Formatting
    = NotFormatting
    | Formatting String
    | FormatFailed String


{-| Wide screens split the editors and output side by side; narrow ones stack
them as sections, one expanded at a time.
-}
type Layout
    = Split
    | Stacked


type Section
    = EditorSection Editor
    | OutputSection


{-| In the split layout either editor can collapse to its header, but not both.
-}
type Editor
    = ElmEditor
    | HtmlEditor


{-| The tab stays chosen across runs, except Share, which has nothing to show
of them. All four are always there: the debugger loads a moment after each run
starts (`canDebug`), and a tab that came and went with it would move the others.
-}
type OutputTab
    = ProgramTab
    | DebuggerTab
    | LogsTab
    | ShareTab



-- INITIAL STATE


{-| Flags are `{ draft, settings, viewportWidth, origin, isMac, neverStarted }`;
draft and settings may be null. `revision` is the saved project at this
address, if any.
The draft in localStorage wins when it's of the same project: edits of that
revision, or of a project never saved when there is no revision.
-}
init : Nav.Key -> Decode.Value -> Maybe Revision -> ( Model, Cmd Msg )
init navKey flags revision =
    let
        stored =
            Decode.decodeValue
                (Decode.field "draft" (Decode.map2 Tuple.pair Draft.revisionDecoder Draft.decoder))
                flags
                |> Result.toMaybe
                |> Maybe.andThen
                    (\( storedRevision, storedDraft ) ->
                        if storedRevision == Maybe.map .id revision then
                            Just storedDraft

                        else
                            Nothing
                    )

        draft =
            case ( stored, revision ) of
                ( Just storedDraft, _ ) ->
                    storedDraft

                ( Nothing, Just saved ) ->
                    saved.project

                ( Nothing, Nothing ) ->
                    { title = "", elm = defaultElm, html = defaultHtml, packages = Draft.defaultPackages }

        settings =
            Decode.decodeValue (Decode.field "settings" Settings.decoder) flags
                |> Result.withDefault Settings.default

        viewportWidth =
            Decode.decodeValue (Decode.field "viewportWidth" Decode.int) flags
                |> Result.withDefault stackedBelow

        origin =
            Decode.decodeValue (Decode.field "origin" Decode.string) flags
                |> Result.withDefault ""

        platform =
            Decode.decodeValue (Decode.field "isMac" Shortcuts.platformDecoder) flags
                |> Result.withDefault Shortcuts.Other

        held =
            Decode.decodeValue (Decode.field "neverStarted" Decode.bool) flags
                |> Result.withDefault False
    in
    ( { navKey = navKey
      , origin = origin
      , revision = revision
      , elmJson = Nothing
      , saving = NotSaving
      , downloading = NotDownloading
      , pendingCompiles = 1
      , copied = Nothing
      , title = draft.title
      , elmCode = draft.elm
      , packages = draft.packages
      , available = []
      , symbol = Nothing
      , catalog = CatalogNotLoaded
      , htmlCode = draft.html
      , status = Compiling
      , requestedHtml = draft.html
      , compiled = Nothing
      , runs = 0
      , held = held
      , logs = []
      , logFilter = ""
      , workbenchRatio = 0.5
      , editorsRatio = 0.75
      , formatting = NotFormatting
      , settings = settings
      , platform = platform
      , modal = Closed
      , layout = layoutFor viewportWidth
      , expanded = EditorSection ElmEditor
      , collapsedEditor = Nothing
      , outputMaximized = False
      , outputTab = ProgramTab
      , canDebug = False
      }
    , Compiler.compile { elm = draft.elm, packages = draft.packages }
    )


{-| The address of what's being edited: its revision's, once it has one.
-}
route : Model -> Route
route model =
    case model.revision of
        Just revision ->
            Route.Revision revision.id

        Nothing ->
            Route.Editor


defaultElm : String
defaultElm =
    """module Main exposing (main)

import Browser
import Html exposing (Html, button, div, text)
import Html.Events exposing (onClick)


type alias Model =
    { count : Int }


initialModel : Model
initialModel =
    { count = 0 }


type Msg
    = Increment
    | Decrement


update : Msg -> Model -> Model
update msg model =
    case msg of
        Increment ->
            { model | count = model.count + 1 }

        Decrement ->
            { model | count = model.count - 1 }


view : Model -> Html Msg
view model =
    div []
        [ button [ onClick Increment ] [ text "+1" ]
        , div [] [ text <| String.fromInt model.count ]
        , button [ onClick Decrement ] [ text "-1" ]
        ]


main : Program () Model Msg
main =
    Browser.sandbox
        { init = initialModel
        , view = view
        , update = update
        }
"""


defaultHtml : String
defaultHtml =
    """<html>
<head>
  <style>
    /* you can style your program here */
  </style>
</head>
<body>
  <main></main>
  <script>
    var app = Elm.Main.init({ node: document.querySelector('main') })
    // you can use ports and stuff here
  </script>
</body>
</html>
"""



-- INPUT


type Msg
    = ChangedTitle String
    | PressedTitleEnter
    | ChangedElm String
    | ChangedHtml String
    | ClickedCompile
    | PressedCompileShortcut
    | ClickedSave
    | GotSaved Draft (Result Http.Error String)
    | ClickedCopy Copyable
    | CopiedTimedOut Copyable
    | ClickedDownload
    | GotOutcome Compiler.Outcome
    | GotLog Output.Log
    | GotRuntimeException String
    | ClickedClearLogs
    | ChangedLogFilter String
    | ResizedWorkbench Float
    | ResizedEditors Float
    | ClickedSettings
    | ClosedModal
    | PressedPaletteShortcut
    | ClickedCommands
    | ChangedCommandQuery String
    | SelectedCommand Int
    | MovedCommandSelection Int
    | RanCommand Msg
    | NoOp
    | ClickedFormat
    | GotFormatOutcome Formatter.Outcome
    | ClickedRename
    | ClickedPackages
    | MovedCursor (Maybe CodeEditor.Symbol)
    | ChangedPackageQuery String
    | GotCatalog (Result Http.Error Catalog)
    | ClickedRetryCatalog
    | ClickedAddPackage Package
    | ClickedRemovePackage Package
    | ClickedAddMissingPackages (List Package)
    | ChangedAppearance Settings.Appearance
    | ChangedFontSize Int
    | ToggledVimMode Bool
    | ToggledLineWrapping Bool
    | ResizedWindow Int
    | ClickedSection Section
    | ClickedEditorHeader Editor
    | ClickedMaximizeOutput
    | ClickedOutputTab OutputTab
    | GotCanDebug



-- TRANSITION


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        ChangedTitle title ->
            let
                renamed =
                    { model | title = title }
            in
            ( renamed, saveDraft renamed )

        PressedTitleEnter ->
            ( model, Task.attempt (\_ -> NoOp) (Dom.blur titleId) )

        ChangedElm elmCode ->
            let
                edited =
                    { model
                        | elmCode = elmCode
                        , formatting =
                            case model.formatting of
                                FormatFailed _ ->
                                    NotFormatting

                                _ ->
                                    model.formatting
                    }
            in
            ( edited, saveDraft edited )

        ChangedHtml htmlCode ->
            let
                edited =
                    { model | htmlCode = htmlCode }
            in
            ( edited, saveDraft edited )

        ClickedCompile ->
            compile (showRun model)

        PressedCompileShortcut ->
            compile (showRun model)

        ClickedSave ->
            if isSaving model.saving || isSaved model then
                ( model, Cmd.none )

            else
                case elmJsonFor model of
                    Just elmJson ->
                        post elmJson model

                    Nothing ->
                        compile { model | saving = AwaitingElmJson }

        GotSaved project (Ok id) ->
            let
                saved =
                    { model | saving = NotSaving, revision = Just { id = id, project = project } }
            in
            ( saved
            , Cmd.batch
                [ Nav.pushUrl model.navKey (Route.toString (Route.Revision id))

                -- Edits made while saving are now edits of the new revision.
                , saveDraft saved
                ]
            )

        GotSaved _ (Err error) ->
            ( { model | saving = SaveFailed (saveError error) }, Cmd.none )

        ClickedCopy copyable ->
            case model.revision of
                Just revision ->
                    ( { model | copied = Just copyable }
                    , Cmd.batch
                        [ Clipboard.copy (copyText model.origin revision copyable)
                        , Task.perform (\_ -> CopiedTimedOut copyable) (Process.sleep 2000)
                        ]
                    )

                Nothing ->
                    ( model, Cmd.none )

        CopiedTimedOut copyable ->
            if model.copied == Just copyable then
                ( { model | copied = Nothing }, Cmd.none )

            else
                ( model, Cmd.none )

        ClickedDownload ->
            if model.downloading == DownloadAwaitingElmJson then
                ( model, Cmd.none )

            else
                case elmJsonFor model of
                    Just elmJson ->
                        download elmJson model

                    Nothing ->
                        compile { model | downloading = DownloadAwaitingElmJson }

        GotOutcome (Compiler.Ready available) ->
            ( { model | available = available }, Cmd.none )

        GotOutcome (Compiler.Project elmJson) ->
            let
                resolved =
                    usePackagesOf elmJson { model | elmJson = Just elmJson }

                ( posted, posting ) =
                    case ( resolved.saving, elmJsonFor resolved ) of
                        ( AwaitingElmJson, Just matching ) ->
                            post matching resolved

                        _ ->
                            ( resolved, Cmd.none )

                ( downloaded, downloading ) =
                    case ( posted.downloading, elmJsonFor posted ) of
                        ( DownloadAwaitingElmJson, Just matching ) ->
                            download matching posted

                        _ ->
                            ( posted, Cmd.none )
            in
            ( downloaded, Cmd.batch [ posting, downloading ] )

        GotOutcome (Compiler.Compiled { js, ms }) ->
            ( finishCompile
                -- With another compile on its way, this one is already stale.
                (if model.held || model.pendingCompiles > 1 then
                    { model | status = Compiled ms }

                 else
                    { model
                        | status = Compiled ms
                        , compiled = Just { js = js, html = model.requestedHtml }
                        , runs = model.runs + 1
                        , canDebug = False
                        , logs = []
                    }
                )
            , Cmd.none
            )

        GotOutcome (Compiler.Failed report) ->
            ( finishCompile { model | status = Failed report }, Cmd.none )

        -- The worker may have died, so no other result is coming.
        GotOutcome (Compiler.Crashed message) ->
            ( finishCompile { model | status = Crashed message, pendingCompiles = 1 }, Cmd.none )

        GotLog log ->
            ( { model | logs = List.take maxLogs (log :: model.logs) }, Cmd.none )

        GotRuntimeException message ->
            ( { model | logs = List.take maxLogs ({ label = "Runtime exception", body = message } :: model.logs) }, Cmd.none )

        ChangedLogFilter logFilter ->
            ( { model | logFilter = logFilter }, Cmd.none )

        ClickedClearLogs ->
            ( { model | logs = [] }, Cmd.none )

        ResizedWorkbench ratio ->
            ( { model | workbenchRatio = ratio }, Cmd.none )

        ResizedEditors ratio ->
            ( { model | editorsRatio = ratio }, Cmd.none )

        ClickedSettings ->
            ( { model | modal = SettingsModal }, Cmd.none )

        PressedPaletteShortcut ->
            case model.modal of
                CommandPalette _ ->
                    ( { model | modal = Closed }, Cmd.none )

                _ ->
                    openPalette model

        ClickedCommands ->
            openPalette model

        ChangedCommandQuery query ->
            ( { model | modal = CommandPalette { query = query, selected = 0 } }
            , scrollToCommand 0
            )

        SelectedCommand index ->
            ( mapPalette (\palette -> { palette | selected = index }) model, Cmd.none )

        MovedCommandSelection delta ->
            case model.modal of
                CommandPalette palette ->
                    let
                        count =
                            List.length (paletteResults model palette.query)

                        selected =
                            if count == 0 then
                                0

                            else
                                modBy count (palette.selected + delta)
                    in
                    ( { model | modal = CommandPalette { palette | selected = selected } }
                    , scrollToCommand selected
                    )

                _ ->
                    ( model, Cmd.none )

        RanCommand command ->
            update command { model | modal = Closed }

        NoOp ->
            ( model, Cmd.none )

        ClickedFormat ->
            case model.formatting of
                Formatting _ ->
                    ( model, Cmd.none )

                _ ->
                    ( { model | formatting = Formatting model.elmCode }, Formatter.format model.elmCode )

        GotFormatOutcome outcome ->
            let
                -- The run ends either way; its result only applies to the
                -- text it was given.
                finish source applied =
                    if model.formatting /= Formatting source then
                        model

                    else if model.elmCode == source then
                        applied

                    else
                        { model | formatting = NotFormatting }
            in
            ( case outcome of
                Formatter.Formatted { source, result } ->
                    finish source { model | elmCode = result, formatting = NotFormatting }

                Formatter.Failed { source, message } ->
                    finish source { model | formatting = FormatFailed message }
            , Cmd.none
            )

        MovedCursor symbol ->
            ( { model | symbol = symbol }, Cmd.none )

        ClickedPackages ->
            loadCatalog { model | modal = PackagesModal { query = "", removed = [] } }

        ChangedPackageQuery query ->
            ( { model | modal = mapPackagesDialog (\dialog -> { dialog | query = query }) model.modal }, Cmd.none )

        GotCatalog (Ok catalog) ->
            ( { model | catalog = CatalogLoaded catalog }, Cmd.none )

        GotCatalog (Err _) ->
            ( { model | catalog = CatalogFailed }, Cmd.none )

        ClickedRetryCatalog ->
            loadCatalog { model | catalog = CatalogNotLoaded }

        ClickedAddPackage package ->
            savePackages (addPackages [ package ] model.packages)
                { model | modal = mapPackagesDialog (\dialog -> { dialog | removed = List.filter (\removed -> removed.name /= package.name) dialog.removed }) model.modal }

        ClickedRemovePackage package ->
            savePackages (List.filter (\installed -> installed.name /= package.name) model.packages)
                { model | modal = mapPackagesDialog (\dialog -> { dialog | removed = package :: dialog.removed }) model.modal }

        ClickedAddMissingPackages packages ->
            let
                ( saved, saving ) =
                    savePackages (addPackages packages model.packages) model

                ( compiled, compiling ) =
                    compile saved
            in
            ( compiled, Cmd.batch [ saving, compiling ] )

        ClickedRename ->
            ( model, Task.attempt (\_ -> NoOp) (Dom.focus titleId) )

        ClosedModal ->
            ( { model | modal = Closed }, Cmd.none )

        ChangedAppearance appearance ->
            updateSettings (\settings -> { settings | appearance = appearance }) model

        ChangedFontSize fontSize ->
            updateSettings (\settings -> { settings | fontSize = fontSize }) model

        ToggledVimMode vimMode ->
            updateSettings (\settings -> { settings | vimMode = vimMode }) model

        ToggledLineWrapping lineWrapping ->
            updateSettings (\settings -> { settings | lineWrapping = lineWrapping }) model

        ResizedWindow width ->
            ( { model | layout = layoutFor width }, Cmd.none )

        ClickedSection section ->
            ( { model | expanded = section }, Cmd.none )

        ClickedMaximizeOutput ->
            ( { model | outputMaximized = not model.outputMaximized }, Cmd.none )

        ClickedOutputTab tab ->
            ( { model | outputTab = tab, expanded = OutputSection }, Cmd.none )

        GotCanDebug ->
            ( { model | canDebug = True }, Cmd.none )

        ClickedEditorHeader editor ->
            ( { model | collapsedEditor = toggleEditor editor model.collapsedEditor }, Cmd.none )


compile : Model -> ( Model, Cmd Msg )
compile model =
    let
        { elm, packages } =
            toDraft model
    in
    ( { model | elmCode = elm, status = Compiling, requestedHtml = model.htmlCode, pendingCompiles = model.pendingCompiles + 1 }
    , Compiler.compile { elm = elm, packages = packages }
    )


{-| Brings the run about to start into view: its output, or its logs or
debugger if those are open.
-}
showRun : Model -> Model
showRun model =
    { model
        | expanded = OutputSection
        , outputTab =
            if model.outputTab == ShareTab then
                ProgramTab

            else
                model.outputTab
        , held = False
    }


{-| For every edit, as it's made: opening or running a project that isn't edited
leaves the draft of another one alone.
-}
saveDraft : Model -> Cmd msg
saveDraft model =
    Draft.save (Maybe.map .id model.revision) (toDraft model)


post : String -> Model -> ( Model, Cmd Msg )
post elmJson model =
    let
        project =
            toDraft model
    in
    ( { model | saving = Posting }
    , Revision.create { project = project, elmJson = elmJson } (GotSaved project)
    )


{-| Whatever is in the editors now, saved or not.
-}
download : String -> Model -> ( Model, Cmd Msg )
download elmJson model =
    ( { model | downloading = NotDownloading }
    , Zip.download { project = toDraft model, elmJson = elmJson }
    )


{-| The last elm.json the compiler built, if it was for the project's current
packages.
-}
elmJsonFor : Model -> Maybe String
elmJsonFor model =
    model.elmJson
        |> Maybe.andThen
            (\elmJson ->
                if Revision.directPackages elmJson == Just (List.sortBy .name model.packages) then
                    Just elmJson

                else
                    Nothing
            )


{-| The compiler may use newer packages than a project was saved with. The
project takes those over, which is no edit: a saved one stays saved.
-}
usePackagesOf : String -> Model -> Model
usePackagesOf elmJson model =
    let
        used =
            Maybe.withDefault [] (Revision.directPackages elmJson)

        upgrade package =
            List.filter (\{ name, version } -> name == package.name && Package.isNewer version package.version) used
                |> List.head
                |> Maybe.withDefault package

        upgradeRevision { id, project } =
            { id = id, project = { project | packages = List.map upgrade project.packages } }
    in
    { model
        | packages = List.map upgrade model.packages
        , revision = Maybe.map upgradeRevision model.revision
    }


{-| Results come in the order compiles were asked for. Once the last one is
in and no elm.json for the current packages came with it, the compiler
couldn't resolve them.
-}
finishCompile : Model -> Model
finishCompile model =
    let
        finished =
            { model | pendingCompiles = max 0 (model.pendingCompiles - 1) }
    in
    if finished.pendingCompiles > 0 then
        finished

    else
        { finished
            | saving =
                if finished.saving == AwaitingElmJson then
                    SaveFailed "This project’s packages couldn’t be resolved, so it can’t be saved yet."

                else
                    finished.saving
            , downloading =
                if finished.downloading == DownloadAwaitingElmJson then
                    DownloadFailed "This project’s packages couldn’t be resolved, so there’s no elm.json to download yet."

                else
                    finished.downloading
        }


isSaving : Saving -> Bool
isSaving saving =
    saving == AwaitingElmJson || saving == Posting


{-| Nothing changed since the revision was loaded or saved.
-}
isSaved : Model -> Bool
isSaved model =
    case model.revision of
        Just revision ->
            sortPackages revision.project == sortPackages (toDraft model)

        Nothing ->
            False


sortPackages : Draft -> Draft
sortPackages draft =
    { draft | packages = List.sortBy .name draft.packages }


saveError : Http.Error -> String
saveError error =
    case error of
        Http.BadStatus 413 ->
            "This project is too large to save (the limit is 1 MB)."

        Http.BadStatus 422 ->
            "The server couldn’t accept this project."

        Http.NetworkError ->
            "Couldn’t reach the server. Check your connection and try again."

        _ ->
            "Saving failed. Try again."


{-| Package changes are saved right away; they take effect on the next
compile.
-}
savePackages : List Package -> Model -> ( Model, Cmd Msg )
savePackages packages model =
    let
        updated =
            { model | packages = packages }
    in
    ( updated, saveDraft updated )


{-| Replaces any other version of the same packages; keeps them sorted.
-}
addPackages : List Package -> List Package -> List Package
addPackages new packages =
    List.sortBy .name (new ++ List.filter (\installed -> not (List.any (\package -> package.name == installed.name) new)) packages)


mapPackagesDialog : (PackagesDialog -> PackagesDialog) -> Modal -> Modal
mapPackagesDialog f modal =
    case modal of
        PackagesModal dialog ->
            PackagesModal (f dialog)

        _ ->
            modal


{-| Packages the compiler has that the code imports from but the project
doesn't depend on directly, with those modules. Only the packages Ellie ships
are known; for those, a missing package is one click away. That wouldn't get an
Elm 0.18 project (elm-lang/core) any further.
-}
missingPackages : Model -> List ( Package, List String )
missingPackages model =
    let
        imports =
            List.filterMap
                (\line ->
                    case String.words line of
                        "import" :: name :: _ ->
                            Just name

                        _ ->
                            Nothing
                )
                (String.lines model.elmCode)
    in
    List.filterMap
        (\{ package, modules } ->
            if List.any (\{ name } -> name == package.name || name == "elm-lang/core") model.packages then
                Nothing

            else
                case List.filter (\name -> List.member name modules) imports of
                    [] ->
                        Nothing

                    used ->
                        Just ( package, used )
        )
        (newestAvailable model.available)


{-| One entry per package, at its newest version, sorted by name.
-}
newestAvailable : List Compiler.Available -> List Compiler.Available
newestAvailable available =
    List.foldl
        (\entry newest ->
            case Dict.get entry.package.name newest of
                Just kept ->
                    if Package.isNewer entry.package.version kept.package.version then
                        Dict.insert entry.package.name entry newest

                    else
                        newest

                Nothing ->
                    Dict.insert entry.package.name entry newest
        )
        Dict.empty
        available
        |> Dict.values


loadCatalog : Model -> ( Model, Cmd Msg )
loadCatalog model =
    case model.catalog of
        CatalogNotLoaded ->
            ( { model | catalog = CatalogLoading }, PackageCatalog.fetch GotCatalog )

        _ ->
            ( model, Cmd.none )


{-| The project as it's compiled, saved and downloaded: with a `module` line.
-}
toDraft : Model -> Draft
toDraft model =
    { title = model.title, elm = Source.withModule model.elmCode, html = model.htmlCode, packages = model.packages }


{-| Links and embeds are of one revision for good: saving again makes new ones.
-}
copyText : String -> Revision -> Copyable -> String
copyText origin revision copyable =
    case copyable of
        Link ->
            origin ++ Route.toString (Route.Revision revision.id)

        EmbedCode ->
            "<iframe src=\""
                ++ origin
                ++ embedPath revision
                ++ "\" style=\"width:100%; height:400px; border:0; overflow:hidden;\" sandbox=\""
                ++ embedSandbox
                ++ "\"></iframe>"


embedPath : Revision -> String
embedPath revision =
    "/embed/" ++ revision.id


{-| An embed runs someone's program on another site, so it's kept from things
like navigating that site. What it opens in a new tab ("Edit on Ellie") leaves
the sandbox: inside it, the editor couldn't download a zip.
-}
embedSandbox : String
embedSandbox =
    "allow-modals allow-forms allow-popups allow-popups-to-escape-sandbox allow-scripts allow-same-origin"


titleId : String
titleId =
    "project-title"


{-| What an untitled project is called.
-}
displayTitle : String -> String
displayTitle title =
    if String.isEmpty (String.trim title) then
        "Untitled"

    else
        String.trim title


updateSettings : (Settings -> Settings) -> Model -> ( Model, Cmd Msg )
updateSettings transform model =
    let
        settings =
            transform model.settings
    in
    ( { model | settings = settings }, Settings.save settings )


{-| Collapses an open editor, or opens a collapsed one. Collapsing the only open
editor opens the other.
-}
toggleEditor : Editor -> Maybe Editor -> Maybe Editor
toggleEditor clicked collapsed =
    if collapsed == Just clicked then
        Nothing

    else
        Just clicked


maxLogs : Int
maxLogs =
    200


{-| Tailwind's `md` breakpoint, in CSS pixels.
-}
stackedBelow : Int
stackedBelow =
    768


layoutFor : Int -> Layout
layoutFor width =
    if width < stackedBelow then
        Stacked

    else
        Split


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Compiler.onOutcome GotOutcome
        , Formatter.onOutcome GotFormatOutcome
        , Events.onResize (\width _ -> ResizedWindow width)
        ]



-- COMMANDS


compileShortcut : Shortcut
compileShortcut =
    { modifiers = [ Shortcuts.Command ], key = Shortcuts.Enter }


formatShortcut : Shortcut
formatShortcut =
    { modifiers = [ Shortcuts.Shift, Shortcuts.Alt ], key = Shortcuts.Letter 'f' }


settingsShortcut : Shortcut
settingsShortcut =
    { modifiers = [ Shortcuts.Command ], key = Shortcuts.Comma }


saveShortcut : Shortcut
saveShortcut =
    { modifiers = [ Shortcuts.Command ], key = Shortcuts.Letter 's' }


paletteShortcut : Shortcut
paletteShortcut =
    { modifiers = [ Shortcuts.Command ], key = Shortcuts.Letter 'k' }


{-| Everything the palette offers, in the order it lists them. Commands that
can't run right now (no debugger, already on) are left out. A command's
shortcut works from anywhere on the page.
-}
commands : Model -> List (CommandPalette.Command Msg)
commands model =
    let
        command group label icon shortcut keywords onRun =
            Just
                { group = group
                , label = label
                , icon = icon
                , shortcut = shortcut
                , keywords = keywords
                , onRun = onRun
                }

        when condition item =
            if condition then
                item

            else
                Nothing

        settings =
            model.settings

        dark =
            Settings.darkFlavor settings.appearance

        appearance label icon value =
            when (settings.appearance /= value)
                (command "Settings" label icon Nothing [ "theme", "appearance", "color" ] (ChangedAppearance value))

        flavor ( value, name ) =
            case settings.appearance of
                Settings.Light ->
                    Nothing

                Settings.System current ->
                    when (current /= value)
                        (command "Settings" ("Use " ++ name ++ " when dark") Icon.moon Nothing [ "catppuccin", "theme", "flavor" ] (ChangedAppearance (Settings.System value)))

                Settings.Dark current ->
                    when (current /= value)
                        (command "Settings" ("Use " ++ name) Icon.moon Nothing [ "catppuccin", "theme", "flavor" ] (ChangedAppearance (Settings.Dark value)))

        larger =
            List.head (List.filter (\size -> size > settings.fontSize) Settings.fontSizes)

        smaller =
            List.head (List.reverse (List.filter (\size -> size < settings.fontSize) Settings.fontSizes))
    in
    List.filterMap identity
        ([ command "Program" "Compile" Icon.play (Just compileShortcut) [ "run", "build", "make" ] PressedCompileShortcut
         , command "Program" ("Format " ++ fileName model) Icon.sparkles (Just formatShortcut) [ "elm-format", "tidy", "pretty" ] ClickedFormat
         , command "Project" "Save" Icon.cloudArrowUp (Just saveShortcut) [ "share", "link", "revision" ] ClickedSave
         , when (model.outputTab /= ShareTab)
            (command "Project" "Share" Icon.share Nothing [ "embed", "iframe", "link", "export", "tab" ] (ClickedOutputTab ShareTab))
         , when (model.revision /= Nothing)
            (command "Project" "Copy link" Icon.link Nothing [ "share", "url", "clipboard" ] (ClickedCopy Link))
         , when (model.revision /= Nothing)
            (command "Project" "Copy embed code" Icon.codeBracket Nothing [ "share", "iframe", "html", "clipboard" ] (ClickedCopy EmbedCode))
         , command "Project" "Download zip" Icon.arrowDownTray Nothing [ "export", "files", "elm.json", "main.elm", "index.html" ] ClickedDownload
         , command "Project" "Rename project" Icon.pencilSquare Nothing [ "title", "name" ] ClickedRename
         , command "Project" "Add a package" Icon.cube Nothing [ "install", "dependency", "packages", "elm.json", "remove" ] ClickedPackages
         , when (model.outputTab /= ProgramTab)
            (command "Output" "Show the output" Icon.computerDesktop Nothing [ "program", "result", "tab" ] (ClickedOutputTab ProgramTab))
         , when (model.outputTab /= DebuggerTab)
            (command "Output" "Show the debugger" Icon.bugAnt Nothing [ "history", "time travel", "tab" ] (ClickedOutputTab DebuggerTab))
         , when (model.outputTab /= LogsTab)
            (command "Output" "Show the logs" Icon.commandLine Nothing [ "console", "debug.log", "tab" ] (ClickedOutputTab LogsTab))
         , when (not (List.isEmpty model.logs))
            (command "Output" "Clear the logs" Icon.trash Nothing [ "console", "debug.log" ] ClickedClearLogs)
         , when (model.layout == Split)
            (if model.outputMaximized then
                command "Output" "Restore the editors" Icon.arrowsPointingIn Nothing [ "maximize", "layout" ] ClickedMaximizeOutput

             else
                command "Output" "Maximize the output" Icon.arrowsPointingOut Nothing [ "fullscreen", "layout" ] ClickedMaximizeOutput
            )
         , command "Settings" "Open settings" Icon.cog (Just settingsShortcut) [ "preferences", "options" ] ClickedSettings
         , appearance "Follow the system appearance" Icon.computerDesktopMini (Settings.System dark)
         , appearance "Use the light appearance" Icon.sun Settings.Light
         , appearance "Use the dark appearance" Icon.moon (Settings.Dark dark)
         ]
            ++ List.map flavor Settings.darkFlavors
            ++ [ if settings.vimMode then
                    command "Settings" "Turn off vim mode" Icon.codeBracketSquare Nothing [ "keys", "bindings" ] (ToggledVimMode False)

                 else
                    command "Settings" "Turn on vim mode" Icon.codeBracketSquare Nothing [ "keys", "bindings" ] (ToggledVimMode True)
               , if settings.lineWrapping then
                    command "Settings" "Turn off line wrapping" Icon.bars3BottomLeft Nothing [ "wrap", "lines" ] (ToggledLineWrapping False)

                 else
                    command "Settings" "Turn on line wrapping" Icon.bars3BottomLeft Nothing [ "wrap", "lines" ] (ToggledLineWrapping True)
               , Maybe.andThen (\size -> command "Settings" ("Increase the font size to " ++ String.fromInt size ++ " px") Icon.magnifyingGlassPlus Nothing [ "bigger", "zoom", "text" ] (ChangedFontSize size)) larger
               , Maybe.andThen (\size -> command "Settings" ("Decrease the font size to " ++ String.fromInt size ++ " px") Icon.magnifyingGlassMinus Nothing [ "smaller", "zoom", "text" ] (ChangedFontSize size)) smaller
               ]
        )


{-| The palette's own shortcut toggles it; the others run their command,
closing whatever dialog is open.
-}
shortcuts : Model -> List ( Shortcut, Msg )
shortcuts model =
    ( paletteShortcut, PressedPaletteShortcut )
        :: List.filterMap
            (\command -> Maybe.map (\shortcut -> ( shortcut, RanCommand command.onRun )) command.shortcut)
            (commands model)


paletteResults : Model -> String -> List (CommandPalette.Command Msg)
paletteResults model query =
    CommandPalette.search query (commands model)


openPalette : Model -> ( Model, Cmd Msg )
openPalette model =
    ( { model | modal = CommandPalette { query = "", selected = 0 } }, Cmd.none )


mapPalette : (Palette -> Palette) -> Model -> Model
mapPalette f model =
    case model.modal of
        CommandPalette palette ->
            { model | modal = CommandPalette (f palette) }

        _ ->
            model


{-| Keeps the selected command in view when the arrows move past the edge of
the list.
-}
scrollToCommand : Int -> Cmd Msg
scrollToCommand index =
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
        (Dom.getElement (CommandPalette.itemId index))
        (Dom.getElement CommandPalette.listId)
        (Dom.getViewportOf CommandPalette.listId)
        |> Task.andThen
            (\scrollTop ->
                case scrollTop of
                    Just y ->
                        Dom.setViewportOf CommandPalette.listId 0 y

                    Nothing ->
                        Task.succeed ()
            )
        |> Task.attempt (\_ -> NoOp)



-- OUTPUT


view : Model -> { title : String, heading : Html Msg, actions : List (Html Msg), content : Html Msg }
view model =
    { title = displayTitle model.title
    , heading =
        Html.div [ Attributes.class "flex min-w-0 items-center gap-x-3" ]
            [ viewTitle model.title
            , viewSave model
            ]
    , actions =
        [ Html.div [ Attributes.class "hidden md:block" ] [ viewStatus { compact = False } model.status ]
        , viewPackagesButton (List.length model.packages)
        , viewCommandsButton model.platform
        , Button.view
            { style = Button.Primary
            , label = "Compile"
            , icon =
                Just
                    (if model.status == Compiling then
                        Icon.spinner

                     else
                        Icon.play
                    )
            , title = Just ("Compile (" ++ String.join " " (Shortcuts.keys model.platform compileShortcut) ++ ")")
            , disabled = model.status == Compiling
            , compact = True
            , onClick = ClickedCompile
            }

        -- Phones need the room for the title; the palette opens settings too.
        , Html.div [ Attributes.class "max-sm:hidden" ]
            [ Button.iconOnly { label = "Settings", icon = Icon.cog, onClick = ClickedSettings } ]
        ]
    , content =
        Html.div [ Attributes.class "h-full" ]
            [ Shortcuts.listen (shortcuts model)
            , case model.layout of
                Split ->
                    SplitPane.view
                        { direction = SplitPane.Horizontal
                        , ratio = model.workbenchRatio
                        , originalRatio = 0.5
                        , minSize = { first = 100, second = 360 }
                        , collapsed =
                            if model.outputMaximized then
                                Just SplitPane.First

                            else
                                Nothing
                        , onResize = ResizedWorkbench
                        , first = viewEditors model
                        , second = viewWorkbench model
                        }

                Stacked ->
                    viewStacked model
            , case model.modal of
                Closed ->
                    Html.text ""

                SettingsModal ->
                    viewSettings model.settings

                PackagesModal dialog ->
                    viewPackages dialog model

                CommandPalette palette ->
                    CommandPalette.view
                        { query = palette.query
                        , selected = palette.selected
                        , results = paletteResults model palette.query
                        , platform = model.platform
                        , onQuery = ChangedCommandQuery
                        , onSelect = SelectedCommand
                        , onMove = MovedCommandSelection
                        , onRun = RanCommand
                        , onClose = ClosedModal
                        }
            ]
    }


viewPackagesButton : Int -> Html Msg
viewPackagesButton count =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.class "inline-flex items-center gap-x-2 rounded-md p-1.5 text-sm font-medium text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve md:px-2"
        , Html.Events.onClick ClickedPackages
        ]
        [ Icon.view [ Icon.class "size-5 md:hidden" ] Icon.cube
        , Html.span [ Attributes.class "sr-only md:not-sr-only" ] [ Html.text "Packages" ]
        , Html.span [ Attributes.class "hidden rounded-full bg-ctp-surface0 px-1.5 text-xs/5 font-medium text-ctp-subtext1 md:inline" ]
            [ Html.text (String.fromInt count) ]
        ]


{-| Opens the command palette; wide screens show its name and shortcut too.
-}
viewCommandsButton : Platform -> Html Msg
viewCommandsButton platform =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.class "inline-flex items-center gap-x-2 rounded-md p-1.5 text-sm font-medium text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve lg:px-2"
        , Attributes.attribute "aria-keyshortcuts"
            (if platform == Shortcuts.Mac then
                "Meta+K"

             else
                "Control+K"
            )
        , Html.Events.onClick ClickedCommands
        ]
        [ Icon.view [ Icon.class "size-5 lg:hidden" ] Icon.bolt
        , Html.span [ Attributes.class "sr-only lg:not-sr-only" ] [ Html.text "Commands" ]
        , Html.span [ Attributes.class "hidden gap-x-1 lg:flex", Attributes.attribute "aria-hidden" "true" ]
            (List.map
                (\key ->
                    Html.kbd [ Attributes.class "min-w-5 rounded border border-ctp-surface1 px-1 text-center font-sans text-xs text-ctp-subtext0" ]
                        [ Html.text key ]
                )
                (Shortcuts.keys platform paletteShortcut)
            )
        ]


{-| Beside the title, since it acts on the project: Save while there are
changes, Saved with a Copy link button once there aren't. Narrow screens show
the icons only.
-}
viewSave : Model -> Html Msg
viewSave model =
    let
        shortcut =
            " (" ++ String.join " " (Shortcuts.keys model.platform saveShortcut) ++ ")"

        quiet =
            "inline-flex shrink-0 items-center gap-x-1 rounded-md px-1.5 py-1 text-xs font-medium focus-visible:outline-2 focus-visible:outline-ctp-mauve"

        label text =
            Html.span [ Attributes.class "max-lg:sr-only" ] [ Html.text text ]

        icon i =
            Icon.view [ Icon.class "size-4 shrink-0" ] i
    in
    if isSaving model.saving then
        Html.span [ Attributes.class (quiet ++ " text-ctp-subtext0"), Attributes.attribute "role" "status" ]
            [ icon Icon.spinner, label "Saving…" ]

    else if isSaved model then
        Html.div [ Attributes.class "flex shrink-0 items-center" ]
            -- Narrow screens show only Copy link; it's only there once saved.
            [ Html.span [ Attributes.class (quiet ++ " text-ctp-subtext0 max-lg:hidden"), Attributes.title "No changes since this revision was saved" ]
                [ icon Icon.check, Html.text "Saved" ]
            , Html.button
                [ Attributes.type_ "button"
                , Attributes.class (quiet ++ " text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text")
                , Attributes.title "Copy this revision's link"
                , Html.Events.onClick (ClickedCopy Link)
                ]
                (if model.copied == Just Link then
                    [ icon Icon.check, label "Copied", Html.span [ Attributes.class "sr-only", Attributes.attribute "role" "status" ] [ Html.text "Link copied" ] ]

                 else
                    [ icon Icon.link, label "Copy link" ]
                )
            ]

    else
        case model.saving of
            SaveFailed message ->
                Html.button
                    [ Attributes.type_ "button"
                    , Attributes.class (quiet ++ " text-ctp-red hover:bg-ctp-red/10")
                    , Attributes.title (message ++ " Click to try again.")
                    , Html.Events.onClick ClickedSave
                    ]
                    [ icon Icon.xCircle
                    , label "Not saved"
                    , Html.span [ Attributes.class "sr-only", Attributes.attribute "role" "alert" ] [ Html.text message ]
                    ]

            _ ->
                Html.button
                    [ Attributes.type_ "button"
                    , Attributes.class (quiet ++ " text-ctp-mauve hover:bg-ctp-surface0")
                    , Attributes.title ("Save a new revision" ++ shortcut)
                    , Html.Events.onClick ClickedSave
                    ]
                    [ icon Icon.cloudArrowUp, label "Save" ]


{-| The project's name, edited in place. Empty shows as "Untitled". The field
is as wide as its text (an invisible copy of it sizes the grid cell), so the
save control sits right after it.
-}
viewTitle : String -> Html Msg
viewTitle title =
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
                (if String.isEmpty title then
                    "Untitled"

                 else
                    title
                )
            ]
        , Html.input
            [ Attributes.id titleId
            , Attributes.type_ "text"
            , Attributes.value title

            -- Otherwise the field's default width of 20 characters sets the
            -- cell's minimum.
            , Attributes.size 1
            , Attributes.placeholder "Untitled"
            , Attributes.attribute "aria-label" "Project name"
            , Attributes.maxlength 100
            , Attributes.autocomplete False
            , Attributes.spellcheck False
            , Attributes.attribute "enterkeyhint" "done"
            , Html.Events.onInput ChangedTitle
            , Html.Events.on "keydown"
                (Decode.field "key" Decode.string
                    |> Decode.andThen
                        (\key ->
                            if key == "Enter" then
                                Decode.succeed PressedTitleEnter

                            else
                                Decode.fail "not Enter"
                        )
                )
            , Attributes.class (text ++ " w-[calc(100%+1rem)] truncate rounded-md bg-transparent text-ctp-text placeholder:text-ctp-subtext0 hover:bg-ctp-surface0/60 focus:bg-ctp-base focus:outline-2 focus:-outline-offset-1 focus:outline-ctp-mauve")
            ]
            []
        ]


{-| `compact` drops the words that only repeat what the color says, for the
narrow output header on phones.
-}
viewStatus : { compact : Bool } -> Status -> Html msg
viewStatus { compact } status =
    case status of
        Compiling ->
            Badge.view { color = Badge.Yellow, label = "Compiling…" }

        Compiled ms ->
            Badge.view
                { color = Badge.Green
                , label =
                    if compact then
                        String.fromInt (round ms) ++ " ms"

                    else
                        "Compiled in " ++ String.fromInt (round ms) ++ " ms"
                }

        Failed report ->
            Badge.view
                { color = Badge.Red
                , label =
                    case Report.count report of
                        1 ->
                            "1 problem"

                        n ->
                            String.fromInt n ++ " problems"
                }

        Crashed _ ->
            Badge.view
                { color = Badge.Red
                , label =
                    if compact then
                        "Crashed"

                    else
                        "Compiler crashed"
                }


viewEditors : Model -> Html Msg
viewEditors model =
    let
        viewEditorPanel editor =
            let
                isOpen =
                    model.collapsedEditor /= Just editor
            in
            Html.div [ Attributes.class "flex h-full flex-col" ]
                [ viewToggleHeader { expanded = isOpen, onClick = ClickedEditorHeader editor } (editorHeader model editor)
                , viewCollapsible isOpen (viewEditor model editor)
                ]
    in
    SplitPane.view
        { direction = SplitPane.Vertical
        , ratio = model.editorsRatio
        , originalRatio = 0.75
        , minSize = { first = headerHeight, second = headerHeight }
        , collapsed =
            Maybe.map
                (\editor ->
                    case editor of
                        ElmEditor ->
                            SplitPane.First

                        HtmlEditor ->
                            SplitPane.Second
                )
                model.collapsedEditor
        , onResize = ResizedEditors
        , first = viewEditorPanel ElmEditor
        , second = viewEditorPanel HtmlEditor
        }


{-| Panel headers are `h-10`; a collapsed editor keeps just its header.
-}
headerHeight : Int
headerHeight =
    40


editorHeader : Model -> Editor -> Header Msg
editorHeader model editor =
    case editor of
        ElmEditor ->
            { icon = Icon.elm, label = fileName model, aside = viewFormatting model.formatting }

        HtmlEditor ->
            { icon = Icon.codeBracket, label = "index.html", aside = [] }


{-| `Main.elm`, or whatever the program's module is called.
-}
fileName : Model -> String
fileName model =
    String.dropLeft (String.length "src/") (Source.path model.elmCode)


{-| The type of the name at the cursor, like a status line; the hover card
shows more. Works with the keyboard and on touch screens. Hidden when the
cursor isn't on a name.
-}
viewSymbolBar : Maybe CodeEditor.Symbol -> Html msg
viewSymbolBar symbol =
    case symbol of
        Just { signature, link } ->
            Html.div [ Attributes.class "flex h-7 shrink-0 items-center gap-x-3 border-t border-ctp-surface0 bg-ctp-mantle px-3 text-xs" ]
                [ Html.code [ Attributes.class "min-w-0 flex-1 truncate text-ctp-subtext1", Attributes.title signature ]
                    [ Html.text (String.join " " (String.words signature)) ]
                , case link of
                    Just { label, url } ->
                        Html.a
                            [ Attributes.href url
                            , Attributes.target "_blank"
                            , Attributes.rel "noopener"
                            , Attributes.title (label ++ " on package.elm-lang.org")
                            , Attributes.class "shrink-0 font-medium text-ctp-mauve hover:underline"
                            ]
                            [ Html.text "Docs ↗" ]

                    Nothing ->
                        Html.text ""
                ]

        Nothing ->
            Html.text ""


viewFormatting : Formatting -> List (Html msg)
viewFormatting formatting =
    case formatting of
        NotFormatting ->
            []

        Formatting _ ->
            [ Html.span [ Attributes.class "flex items-center gap-x-1.5 text-xs text-ctp-subtext0" ]
                [ Icon.view [ Icon.class "size-3.5 text-ctp-mauve" ] Icon.spinner
                , Html.text "Formatting…"
                ]
            ]

        FormatFailed message ->
            [ Html.span
                [ Attributes.class "truncate text-xs text-ctp-red"
                , Attributes.title "Compile to see the full error."
                ]
                [ Html.text ("Can’t format: " ++ message) ]
            ]


viewEditor : Model -> Editor -> Html Msg
viewEditor model editor =
    case editor of
        ElmEditor ->
            Html.div [ Attributes.class "flex h-full flex-col" ]
                [ Html.div [ Attributes.class "min-h-0 flex-1" ]
                    [ CodeEditor.view
                        { value = model.elmCode
                        , mode = CodeEditor.Elm
                        , linterMessages = linterMessages model.status
                        , fontSize = model.settings.fontSize
                        , vimMode = model.settings.vimMode
                        , lineWrapping = model.settings.lineWrapping
                        , onChange = Just ChangedElm
                        , onSymbol = Just MovedCursor
                        , jump = Nothing
                        }
                    ]
                , viewSymbolBar model.symbol
                ]

        HtmlEditor ->
            CodeEditor.view
                { value = model.htmlCode
                , mode = CodeEditor.Html
                , linterMessages = []
                , fontSize = model.settings.fontSize
                , vimMode = model.settings.vimMode
                , lineWrapping = model.settings.lineWrapping
                , onChange = Just ChangedHtml
                , onSymbol = Nothing
                , jump = Nothing
                }


linterMessages : Status -> List CodeEditor.LinterMessage
linterMessages status =
    case status of
        Failed report ->
            Report.problems report
                |> List.map
                    (\problem ->
                        { message = problem.title
                        , from = problem.region.start
                        , to = problem.region.end
                        }
                    )

        _ ->
            []


type alias Header msg =
    { icon : Icon
    , label : String
    , aside : List (Html msg)
    }


{-| A panel header that opens and closes its panel.
-}
viewToggleHeader : { expanded : Bool, onClick : msg } -> Header msg -> Html msg
viewToggleHeader { expanded, onClick } header =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.class "flex h-10 w-full shrink-0 items-center gap-x-2 border-b border-ctp-surface0 bg-ctp-mantle px-3 text-left hover:bg-ctp-surface0/50 focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-ctp-mauve"
        , Attributes.attribute "aria-expanded"
            (if expanded then
                "true"

             else
                "false"
            )
        , Html.Events.onClick onClick
        ]
        (viewHeaderContent header
            ++ [ Icon.view
                    [ Icon.classList
                        [ ( "size-5 shrink-0 text-ctp-overlay1 transition-transform duration-300", True )
                        , ( "rotate-180", expanded )
                        ]
                    ]
                    Icon.chevronDown
               ]
        )


viewHeaderContent : Header msg -> List (Html msg)
viewHeaderContent { icon, label, aside } =
    [ Icon.view [ Icon.class "size-4 shrink-0 text-ctp-overlay1" ] icon
    , Html.span [ Attributes.class "min-w-0 truncate text-sm font-medium text-ctp-subtext1" ] [ Html.text label ]
    , Html.div [ Attributes.class "ml-auto flex items-center gap-x-2" ] aside
    ]


{-| Content under a toggle header. Closed content stays mounted, so editors keep
their state, but can't be focused.
-}
viewCollapsible : Bool -> Html msg -> Html msg
viewCollapsible isOpen content =
    Html.div
        [ Attributes.class "min-h-0 flex-1 overflow-hidden"
        , Attributes.property "inert" (Encode.bool (not isOpen))
        ]
        [ content ]


viewWorkbench : Model -> Html Msg
viewWorkbench model =
    Html.div [ Attributes.class "flex h-full flex-col" ]
        [ Html.div [ Attributes.class "@container flex h-10 shrink-0 items-center gap-x-2 border-b border-ctp-surface0 bg-ctp-mantle px-2" ]
            [ viewOutputTabs model
            , Html.div [ Attributes.class "ml-auto flex items-center" ]
                [ Button.iconOnly
                    { label =
                        if model.outputMaximized then
                            "Restore the editors"

                        else
                            "Maximize the output"
                    , icon =
                        if model.outputMaximized then
                            Icon.arrowsPointingIn

                        else
                            Icon.arrowsPointingOut
                    , onClick = ClickedMaximizeOutput
                    }
                ]
            ]
        , Html.div [ Attributes.class "min-h-0 flex-1" ] [ viewOutput model ]
        ]


{-| The program's output, debugger and logs, and sharing the project. Like
Ellie's workbench, the others take over the output pane while the program
keeps running underneath. No tab ever changes width, so they stay put.

Goes in a `@container`: a narrow one has no room for the icons, and scrolls
the tabs if they still don't fit.

-}
viewOutputTabs : Model -> Html Msg
viewOutputTabs model =
    let
        viewTab tab icon label extra =
            Html.button
                [ Attributes.type_ "button"
                , Attributes.attribute "role" "tab"
                , Attributes.attribute "aria-selected"
                    (if model.outputTab == tab then
                        "true"

                     else
                        "false"
                    )
                , Attributes.class "relative flex shrink-0 items-center gap-x-1.5 rounded-md px-1.5 py-1 text-sm font-medium text-ctp-subtext0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve aria-selected:bg-ctp-surface0 aria-selected:text-ctp-text @md:px-2"
                , Html.Events.onClick (ClickedOutputTab tab)
                ]
                (Icon.view [ Icon.class "hidden size-4 shrink-0 @md:block" ] icon
                    :: Html.text label
                    :: extra
                )

        logCount =
            List.length model.logs

        -- Wide enough for "99+" from the start. A narrow container only has
        -- room for a dot. Each run starts from 0; the transitions soften that.
        viewLogCount =
            [ Html.span
                [ Attributes.classList
                    [ ( "rounded-full text-center text-xs/5 font-medium transition-colors @max-md:sr-only @md:w-8", True )
                    , ( "text-ctp-overlay1", logCount == 0 )
                    , ( "bg-ctp-surface1 text-ctp-subtext1", logCount > 0 )
                    ]
                ]
                [ Html.text
                    (if logCount > 99 then
                        "99+"

                     else
                        String.fromInt logCount
                    )
                ]
            , Html.span
                [ Attributes.classList
                    [ ( "absolute top-1 right-0.5 size-1.5 rounded-full bg-ctp-mauve transition-opacity @md:hidden", True )
                    , ( "opacity-0", logCount == 0 )
                    ]
                ]
                []
            ]
    in
    Html.div
        [ Attributes.attribute "role" "tablist"

        -- The padding keeps focus outlines from being cut off.
        , Attributes.class "-m-0.5 flex min-w-0 items-center gap-x-1 overflow-x-auto p-0.5 [scrollbar-width:none]"
        ]
        [ viewTab ProgramTab Icon.computerDesktop "Output" []
        , viewTab DebuggerTab Icon.bugAnt "Debug" []
        , viewTab LogsTab Icon.commandLine "Logs" viewLogCount
        , viewTab ShareTab Icon.share "Share" []
        ]


viewOutput : Model -> Html Msg
viewOutput model =
    Html.div [ Attributes.class "relative h-full" ]
        [ case model.compiled of
            Just compiled ->
                Html.div [ Attributes.class "h-full" ]
                    [ Html.Keyed.node "div"
                        [ Attributes.class "h-full" ]
                        [ ( String.fromInt model.runs
                          , Output.view
                                { html = compiled.html
                                , elmSource = Just compiled.js
                                , showDebugger = model.outputTab == DebuggerTab
                                , onLog = GotLog
                                , onRuntimeException = GotRuntimeException
                                , onCanDebug = GotCanDebug
                                }
                          )
                        ]
                    , if model.outputTab == DebuggerTab && not model.canDebug then
                        viewNoDebugger

                      else
                        Html.text ""
                    ]

            Nothing ->
                if model.held then
                    Html.div [ Attributes.class "flex h-full flex-col" ]
                        [ viewEmptyTab
                            { icon = Icon.arrowPath
                            , title = "This program isn’t running"
                            , description = "It froze the page last time, probably with an endless loop. Compile to run it again."
                            }
                        ]

                else
                    Html.div [ Attributes.class "flex h-full flex-col items-center justify-center gap-y-3 text-sm text-ctp-subtext0" ]
                        [ Icon.view [ Icon.class "size-6 text-ctp-mauve" ] Icon.spinner
                        , Html.text "Loading the compiler…"
                        ]
        , viewProblems model
        , case model.outputTab of
            LogsTab ->
                viewLogs model.logFilter model.logs

            ShareTab ->
                viewShare model

            ProgramTab ->
                Html.text ""

            DebuggerTab ->
                Html.text ""
        ]


{-| Over the program until its debugger loads, or for as long as it runs if it
has none.
-}
viewNoDebugger : Html msg
viewNoDebugger =
    Html.div [ Attributes.class "absolute inset-0 bg-ctp-base" ]
        [ Html.div [ Attributes.class "flex h-full animate-fade-in-late flex-col" ]
            [ viewEmptyTab
                { icon = Icon.bugAnt
                , title = "No debugger yet"
                , description = "It opens here when the program starts, if it’s a Browser.sandbox, element, document or application."
                }
            ]
        ]


{-| What a tab says while it has nothing to show.
-}
viewEmptyTab : { icon : Icon, title : String, description : String } -> Html msg
viewEmptyTab { icon, title, description } =
    Html.div [ Attributes.class "flex flex-1 flex-col items-center justify-center gap-y-2 px-6 text-center" ]
        [ Icon.view [ Icon.class "size-8 text-ctp-overlay0" ] icon
        , Html.p [ Attributes.class "text-sm font-medium text-ctp-text" ] [ Html.text title ]
        , Html.p [ Attributes.class "max-w-sm text-sm text-ctp-subtext0" ] [ Html.text description ]
        ]


{-| Every section stays mounted, so the editors keep their state and the
program keeps running while collapsed.
-}
viewStacked : Model -> Html Msg
viewStacked model =
    let
        viewEditorSection editor =
            let
                isExpanded =
                    model.expanded == EditorSection editor
            in
            viewSection isExpanded
                (viewToggleHeader { expanded = isExpanded, onClick = ClickedSection (EditorSection editor) } (editorHeader model editor))
                (viewEditor model editor)

        outputExpanded =
            model.expanded == OutputSection
    in
    Html.div [ Attributes.class "flex h-full flex-col" ]
        [ viewEditorSection ElmEditor
        , viewEditorSection HtmlEditor
        , viewSection outputExpanded (viewOutputSectionHeader outputExpanded model) (viewOutput model)
        ]


{-| The output section's tabs are its header: choosing one also opens the
section.
-}
viewOutputSectionHeader : Bool -> Model -> Html Msg
viewOutputSectionHeader isExpanded model =
    Html.div [ Attributes.class "@container flex h-10 w-full shrink-0 items-center gap-x-2 border-b border-ctp-surface0 bg-ctp-mantle pl-1.5" ]
        [ viewOutputTabs model
        , Html.button
            [ Attributes.type_ "button"
            , Attributes.class "flex h-full shrink-0 grow items-center justify-end gap-x-2 pr-3 focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-ctp-mauve"
            , Attributes.attribute "aria-expanded"
                (if isExpanded then
                    "true"

                 else
                    "false"
                )
            , Attributes.attribute "aria-label" "Output"
            , Html.Events.onClick (ClickedSection OutputSection)
            ]
            [ viewStatus { compact = True } model.status
            , Icon.view
                [ Icon.classList
                    [ ( "size-5 shrink-0 text-ctp-overlay1 transition-transform duration-300", True )
                    , ( "rotate-180", isExpanded )
                    ]
                ]
                Icon.chevronDown
            ]
        ]


{-| Collapsed sections shrink to their header; the expanded one grows into the
rest of the screen.
-}
viewSection : Bool -> Html Msg -> Html Msg -> Html Msg
viewSection isExpanded header content =
    Html.section
        [ Attributes.classList
            [ ( "flex min-h-0 shrink-0 basis-10 flex-col transition-[flex-grow] duration-300 ease-in-out", True )
            , ( "grow", isExpanded )
            ]
        ]
        [ header
        , viewCollapsible isExpanded content
        ]


viewProblems : Model -> Html Msg
viewProblems model =
    case model.status of
        Failed report ->
            Html.div [ Attributes.class "absolute inset-0 overflow-auto overscroll-contain bg-ctp-base" ]
                [ viewMissingPackages (missingPackages model)
                , Errors.view { onJump = Nothing } report
                ]

        Crashed message ->
            Html.div [ Attributes.class "absolute inset-0 overflow-auto overscroll-contain bg-ctp-base" ] [ Errors.viewCrash message ]

        _ ->
            Html.text ""


{-| `Debug.log` calls and runtime exceptions, newest first, filtered by label.
-}
viewLogs : String -> List Output.Log -> Html Msg
viewLogs filter logs =
    let
        needle =
            String.toLower (String.trim filter)

        shown =
            if String.isEmpty needle then
                logs

            else
                List.filter (\log -> String.contains needle (String.toLower log.label)) logs
    in
    Html.div [ Attributes.class "absolute inset-0 flex flex-col bg-ctp-base" ]
        [ Html.div [ Attributes.class "flex shrink-0 items-center gap-x-2 border-b border-ctp-surface0 p-2" ]
            [ Html.div [ Attributes.class "grid min-w-0 flex-1 grid-cols-1" ]
                [ Html.input
                    [ Attributes.type_ "search"
                    , Attributes.placeholder "Filter by label"
                    , Attributes.attribute "aria-label" "Filter logs by label"
                    , Attributes.value filter
                    , Html.Events.onInput ChangedLogFilter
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
                , onClick = ClickedClearLogs
                }
            ]
        , if List.isEmpty logs then
            viewEmptyTab
                { icon = Icon.commandLine
                , title = "No logs yet"
                , description = "Debug.log calls show up here while the program runs."
                }

          else if List.isEmpty shown then
            viewEmptyTab
                { icon = Icon.commandLine
                , title = "No logs match"
                , description = "Try another label."
                }

          else
            Html.ol [ Attributes.class "min-h-0 flex-1 divide-y divide-ctp-surface0/60 overflow-auto overscroll-contain font-mono text-xs" ]
                (List.map
                    (\log ->
                        Html.li [ Attributes.class "flex gap-x-3 px-3 py-1.5" ]
                            [ Html.span [ Attributes.class "shrink-0 text-ctp-lavender" ] [ Html.text log.label ]
                            , Html.span [ Attributes.class "break-all text-ctp-subtext1" ] [ Html.text log.body ]
                            ]
                    )
                    shown
                )
        ]


{-| Taking the project elsewhere: a zip of what's in the editors now, and the
link and embed of the last saved revision.
-}
viewShare : Model -> Html Msg
viewShare model =
    let
        section heading content =
            Html.section [ Attributes.class "space-y-2" ] (viewGroupHeading heading :: content)

        copyField revision copyable label =
            CopyText.view
                { text = copyText model.origin revision copyable
                , label = label
                , copied = model.copied == Just copyable
                , onCopy = ClickedCopy copyable
                }
    in
    Html.div [ Attributes.class "@container absolute inset-0 overflow-auto overscroll-contain bg-ctp-base" ]
        [ Html.div [ Attributes.class "mx-auto max-w-3xl space-y-6 p-4 @lg:p-6" ]
            (section "Download" [ viewDownload (Source.path model.elmCode) model.downloading ]
                :: (case model.revision of
                        Nothing ->
                            [ section "Link and embed"
                                [ viewSavePrompt model.saving "Save the project to get a link to it, and an embed for other sites." ]
                            ]

                        Just revision ->
                            [ if isSaved model then
                                Html.text ""

                              else
                                Html.div [ Attributes.class "rounded-md bg-ctp-yellow/10 p-4 outline-1 -outline-offset-1 outline-ctp-yellow/30" ]
                                    [ viewSavePrompt model.saving "Your latest changes aren’t in this link and embed. Save to get new ones." ]
                            , section "Link"
                                [ copyField revision Link "Copy the link"
                                , Html.p [ Attributes.class "text-sm text-ctp-subtext0" ]
                                    [ Html.text "Medium and other sites that support oEmbed turn it into an embed." ]
                                ]
                            , section "Embed" [ copyField revision EmbedCode "Copy the embed code" ]
                            , section "Preview" [ viewEmbedPreview revision ]
                            ]
                   )
            )
        ]


viewDownload : String -> Downloading -> Html Msg
viewDownload path downloading =
    viewShareAction
        { description =
            [ Html.text ("elm.json, " ++ path ++ " and index.html. Build them with ")
            , Html.code [ Attributes.class "font-mono text-xs whitespace-nowrap text-ctp-text" ] [ Html.text ("elm make " ++ path ++ " --output=elm.js") ]
            , Html.text ", then open index.html."
            ]
        , error =
            case downloading of
                DownloadFailed message ->
                    Just message

                _ ->
                    Nothing
        , button =
            if downloading == DownloadAwaitingElmJson then
                { style = Button.Secondary, label = "Preparing…", icon = Icon.spinner, disabled = True, onClick = ClickedDownload }

            else
                { style = Button.Secondary, label = "Download zip", icon = Icon.arrowDownTray, disabled = False, onClick = ClickedDownload }
        }


viewSavePrompt : Saving -> String -> Html Msg
viewSavePrompt saving prompt =
    viewShareAction
        { description = [ Html.text prompt ]
        , error =
            case saving of
                SaveFailed message ->
                    Just message

                _ ->
                    Nothing
        , button =
            if isSaving saving then
                { style = Button.Primary, label = "Saving…", icon = Icon.spinner, disabled = True, onClick = ClickedSave }

            else
                { style = Button.Primary, label = "Save", icon = Icon.cloudArrowUp, disabled = False, onClick = ClickedSave }
        }


{-| What a button does, or why it couldn't, beside the button.
-}
viewShareAction :
    { description : List (Html Msg)
    , error : Maybe String
    , button : { style : Button.Style, label : String, icon : Icon, disabled : Bool, onClick : Msg }
    }
    -> Html Msg
viewShareAction { description, error, button } =
    Html.div [ Attributes.class "flex flex-col items-start gap-x-6 gap-y-3 @md:flex-row @md:items-center @md:justify-between" ]
        [ case error of
            Just message ->
                Html.p [ Attributes.class "text-sm text-ctp-red", Attributes.attribute "role" "alert" ] [ Html.text message ]

            Nothing ->
                Html.p [ Attributes.class "text-sm text-ctp-subtext0" ] description
        , Html.div [ Attributes.class "shrink-0" ]
            [ Button.view
                { style = button.style
                , label = button.label
                , icon = Just button.icon
                , title = Nothing
                , disabled = button.disabled
                , compact = False
                , onClick = button.onClick
                }
            ]
        ]


{-| The embed as other sites show it: the same height and sandbox.
-}
viewEmbedPreview : Revision -> Html msg
viewEmbedPreview revision =
    -- Each revision gets a new frame. Sending the old one to another address
    -- would add to the browser's history, and Back would only undo that.
    Html.Keyed.node "div"
        [ Attributes.class "overflow-hidden rounded-md outline-1 outline-ctp-surface1" ]
        [ ( revision.id
          , Html.iframe
                [ Attributes.src (embedPath revision)
                , Attributes.sandbox embedSandbox
                , Attributes.title "Preview of the embed"
                , Attributes.class "block h-[400px] w-full"
                ]
                []
          )
        ]


packageSearchId : String
packageSearchId =
    "package-search"


{-| With no query, the project's packages; while typing, the best matches
among the latest releases. Search only ever offers a package's latest version;
a project that already has an older one keeps it until updated.
-}
viewPackages : PackagesDialog -> Model -> Html Msg
viewPackages { query, removed } model =
    Modal.view
        { onClose = Just ClosedModal
        , initialFocusId = Just packageSearchId
        , title = "Packages"
        , body =
            [ Html.div [ Attributes.class "sticky -top-5 z-10 -mx-5 -mt-5 bg-ctp-mantle px-5 pt-5 pb-3" ]
                [ Html.div [ Attributes.class "grid grid-cols-1" ]
                    [ Html.input
                        [ Attributes.id packageSearchId
                        , Attributes.type_ "search"
                        , Attributes.value query
                        , Attributes.placeholder "Search package.elm-lang.org"
                        , Attributes.attribute "aria-label" "Search package.elm-lang.org"
                        , Attributes.autocomplete False
                        , Attributes.spellcheck False
                        , Html.Events.onInput ChangedPackageQuery
                        , Attributes.class "col-start-1 row-start-1 block w-full rounded-md bg-ctp-base py-2 pr-3 pl-9 text-base text-ctp-text outline-1 -outline-offset-1 outline-ctp-surface1 placeholder:text-ctp-overlay1 focus:outline-2 focus:-outline-offset-2 focus:outline-ctp-mauve sm:text-sm/6"
                        ]
                        []
                    , Icon.view [ Icon.class "pointer-events-none col-start-1 row-start-1 ml-3 size-4 self-center text-ctp-overlay1" ] Icon.magnifyingGlass
                    ]
                ]
            , if String.isEmpty (String.trim query) then
                viewInstalledPackages removed model

              else
                viewPackageResults query model
            ]
        }


{-| The project's packages, with any removed while the dialog is open (so a
removal can be undone), then a few suggestions.
-}
viewInstalledPackages : List Package -> Model -> Html Msg
viewInstalledPackages removed model =
    let
        rows =
            List.sortBy (Tuple.first >> .name)
                (List.map (\package -> ( package, True )) model.packages
                    ++ List.map (\package -> ( package, False )) removed
                )

        isListed name =
            List.any (\( package, _ ) -> package.name == name) rows

        suggestions =
            case model.catalog of
                CatalogLoaded catalog ->
                    List.filterMap (\name -> PackageCatalog.find name catalog) suggestedPackages
                        |> List.filter (\entry -> not (isListed entry.package.name))

                _ ->
                    []
    in
    Html.div [ Attributes.class "flex flex-col gap-y-6" ]
        [ Html.section []
            [ viewGroupHeading "In this project"
            , Html.ul [ Attributes.class "divide-y divide-ctp-surface0" ]
                (List.map
                    (\( package, installed ) ->
                        if installed then
                            viewInstalledPackage model package

                        else
                            viewRemovedPackage package
                    )
                    rows
                )
            ]
        , if List.isEmpty suggestions then
            Html.text ""

          else
            Html.section []
                [ viewGroupHeading "Suggested"
                , Html.ul [ Attributes.class "divide-y divide-ctp-surface0" ]
                    (List.map (viewPackageResult model) suggestions)
                ]
        , Html.p [ Attributes.class "text-sm text-ctp-subtext0" ]
            [ Html.text "Search package.elm-lang.org above for anything else. Changes apply when you compile." ]
        ]


{-| Small, broadly useful packages. Big ones (elm-ui, elm-css) are a search
away instead.
-}
suggestedPackages : List String
suggestedPackages =
    [ "elm/http", "elm/json", "elm/random", "elm/svg", "elm/time" ]


viewRemovedPackage : Package -> Html Msg
viewRemovedPackage package =
    Html.li [ Attributes.class "flex items-center gap-x-3 py-3" ]
        [ Html.div [ Attributes.class "min-w-0 flex-1 opacity-60" ]
            [ Html.p [ Attributes.class "truncate text-sm font-medium text-ctp-subtext0 line-through" ] [ Html.text package.name ]
            , Html.p [ Attributes.class "mt-0.5 text-xs text-ctp-subtext0" ]
                [ Html.span [ Attributes.class "font-mono" ] [ Html.text (Package.versionToString package.version) ]
                , Html.text " · Removed"
                ]
            ]
        , Html.button
            [ Attributes.type_ "button"
            , Attributes.class "shrink-0 rounded-md px-2 py-1 text-xs font-semibold text-ctp-mauve hover:bg-ctp-surface0 focus-visible:outline-2 focus-visible:outline-ctp-mauve"
            , Html.Events.onClick (ClickedAddPackage package)
            ]
            [ Html.text "Undo" ]
        ]


{-| Above compile errors: packages the code imports from that the project
lacks, most likely removed by mistake.
-}
viewMissingPackages : List ( Package, List String ) -> Html Msg
viewMissingPackages missing =
    case missing of
        [] ->
            Html.text ""

        _ ->
            Html.div [ Attributes.class "m-4 rounded-md bg-ctp-yellow/10 p-4 outline-1 -outline-offset-1 outline-ctp-yellow/30" ]
                [ Html.div [ Attributes.class "flex gap-x-3" ]
                    [ Icon.view [ Icon.class "size-5 shrink-0 text-ctp-yellow" ] Icon.cube
                    , Html.div [ Attributes.class "min-w-0 text-sm text-ctp-text" ]
                        [ Html.p [ Attributes.class "font-medium" ]
                            [ Html.text "The code imports from packages this project doesn’t have" ]
                        , Html.ul [ Attributes.class "mt-2 space-y-1 text-ctp-subtext1" ]
                            (List.map
                                (\( package, modules ) ->
                                    Html.li []
                                        [ Html.span [ Attributes.class "font-medium text-ctp-text" ] [ Html.text package.name ]
                                        , Html.text (" for " ++ String.join ", " modules)
                                        ]
                                )
                                missing
                            )
                        , Html.div [ Attributes.class "mt-3" ]
                            [ Button.view
                                { style = Button.Primary
                                , label =
                                    case missing of
                                        [ ( package, _ ) ] ->
                                            "Add " ++ package.name ++ " and compile"

                                        _ ->
                                            "Add them and compile"
                                , icon = Nothing
                                , title = Nothing
                                , disabled = False
                                , compact = False
                                , onClick = ClickedAddMissingPackages (List.map Tuple.first missing)
                                }
                            ]
                        ]
                    ]
                ]


viewGroupHeading : String -> Html msg
viewGroupHeading label =
    Html.h3 [ Attributes.class "text-xs/6 font-semibold tracking-wide text-ctp-overlay1 uppercase" ]
        [ Html.text label ]


viewInstalledPackage : Model -> Package -> Html Msg
viewInstalledPackage model package =
    let
        latest =
            case model.catalog of
                CatalogLoaded catalog ->
                    PackageCatalog.find package.name catalog
                        |> Maybe.map (.package >> .version)
                        |> Maybe.andThen
                            (\version ->
                                if Package.isNewer version package.version then
                                    Just version

                                else
                                    Nothing
                            )

                _ ->
                    Nothing
    in
    Html.li [ Attributes.class "flex items-center gap-x-3 py-3" ]
        [ Html.div [ Attributes.class "min-w-0 flex-1" ]
            [ viewPackageName package
            , Html.p [ Attributes.class "mt-0.5 flex flex-wrap gap-x-2 text-xs text-ctp-subtext0" ]
                (Html.span [ Attributes.class "font-mono" ] [ Html.text (Package.versionToString package.version) ]
                    :: viewAvailability model package
                )
            ]
        , case latest of
            Just version ->
                Html.button
                    [ Attributes.type_ "button"
                    , Attributes.class "shrink-0 rounded-md px-2 py-1 text-xs font-semibold text-ctp-mauve hover:bg-ctp-surface0 focus-visible:outline-2 focus-visible:outline-ctp-mauve"
                    , Html.Events.onClick (ClickedAddPackage { package | version = version })
                    ]
                    [ Html.text ("Update to " ++ Package.versionToString version) ]

            Nothing ->
                Html.text ""
        , if package.name == "elm/core" then
            Html.span [ Attributes.class "shrink-0 px-2 text-xs text-ctp-overlay1" ] [ Html.text "Required" ]

          else
            Button.iconOnly { label = "Remove " ++ package.name, icon = Icon.x, onClick = ClickedRemovePackage package }
        ]


viewPackageResults : String -> Model -> Html Msg
viewPackageResults query model =
    case model.catalog of
        CatalogLoaded catalog ->
            case PackageCatalog.search query catalog of
                [] ->
                    Html.p [ Attributes.class "py-10 text-center text-sm text-ctp-subtext0" ]
                        [ Html.text ("No packages match “" ++ String.trim query ++ "”.") ]

                results ->
                    Html.ul [ Attributes.class "divide-y divide-ctp-surface0" ]
                        (List.map (viewPackageResult model) results)

        CatalogFailed ->
            Html.div [ Attributes.class "flex flex-col items-center gap-y-3 py-10 text-center text-sm text-ctp-subtext0" ]
                [ Html.p [] [ Html.text "Couldn’t load the package list." ]
                , Button.view
                    { style = Button.Secondary
                    , label = "Try again"
                    , icon = Nothing
                    , title = Nothing
                    , disabled = False
                    , compact = False
                    , onClick = ClickedRetryCatalog
                    }
                ]

        _ ->
            Html.div [ Attributes.class "flex items-center justify-center gap-x-2 py-10 text-sm text-ctp-subtext0" ]
                [ Icon.view [ Icon.class "size-4 text-ctp-mauve" ] Icon.spinner
                , Html.text "Loading packages…"
                ]


viewPackageResult : Model -> PackageCatalog.Entry -> Html Msg
viewPackageResult model { package, summary } =
    let
        installed =
            List.filter (\p -> p.name == package.name) model.packages |> List.head
    in
    Html.li [ Attributes.class "flex items-start gap-x-3 py-3" ]
        [ Html.div [ Attributes.class "min-w-0 flex-1" ]
            [ Html.div [ Attributes.class "flex flex-wrap items-baseline gap-x-2" ]
                [ viewPackageName package
                , Html.span [ Attributes.class "font-mono text-xs text-ctp-overlay1" ] [ Html.text (Package.versionToString package.version) ]
                ]
            , Html.p [ Attributes.class "mt-0.5 line-clamp-2 text-sm text-ctp-subtext0" ] [ Html.text summary ]
            , Html.p [ Attributes.class "flex flex-wrap gap-x-2 text-xs" ] (viewAvailability model package)
            ]
        , case installed of
            Just current ->
                if current.version == package.version then
                    Html.span [ Attributes.class "flex shrink-0 items-center gap-x-1 py-1.5 text-sm font-medium text-ctp-green" ]
                        [ Icon.view [ Icon.class "size-4" ] Icon.check, Html.text "Added" ]

                else
                    Button.view
                        { style = Button.Secondary
                        , label = "Update"
                        , icon = Nothing
                        , title = Just ("Replace " ++ Package.versionToString current.version ++ " with " ++ Package.versionToString package.version)
                        , disabled = False
                        , compact = False
                        , onClick = ClickedAddPackage package
                        }

            Nothing ->
                Button.view
                    { style = Button.Secondary
                    , label = "Add"
                    , icon = Nothing
                    , title = Nothing
                    , disabled = False
                    , compact = False
                    , onClick = ClickedAddPackage package
                    }
        ]


{-| `author/` dimmed, the project name prominent; links to its docs.
-}
viewPackageName : Package -> Html msg
viewPackageName package =
    let
        ( author, project ) =
            case String.split "/" package.name of
                [ a, p ] ->
                    ( a ++ "/", p )

                _ ->
                    ( "", package.name )
    in
    Html.a
        [ Attributes.href (Package.docsUrl package)
        , Attributes.target "_blank"
        , Attributes.rel "noopener"
        , Attributes.class "min-w-0 truncate text-sm font-medium text-ctp-text hover:underline focus-visible:outline-2 focus-visible:outline-ctp-mauve"
        ]
        [ Html.span [ Attributes.class "text-ctp-subtext0" ] [ Html.text author ]
        , Html.text project
        ]


{-| Only the packages Ellie ships with compile, until it can download others.
Says nothing until the compiler has said which those are.
-}
viewAvailability : Model -> Package -> List (Html msg)
viewAvailability model package =
    if List.isEmpty model.available || List.any (\available -> available.package == package) model.available then
        []

    else
        [ Html.span [ Attributes.class "text-ctp-yellow" ] [ Html.text "Not downloadable yet" ] ]


viewSettings : Settings -> Html Msg
viewSettings settings =
    Modal.view
        { onClose = Just ClosedModal
        , initialFocusId = Nothing
        , title = "Settings"
        , body =
            [ Html.div [ Attributes.class "space-y-6" ]
                [ viewSettingsGroup "Appearance"
                    (viewSetting
                        { id = "settings-appearance"
                        , label = "Mode"
                        , description = "Light, dark, or match your device."
                        , stackOnMobile = True
                        }
                        (viewAppearanceModes settings.appearance)
                        :: viewFlavors settings.appearance
                    )
                , viewSettingsGroup "Editor"
                    [ viewSetting
                        { id = "settings-font-size"
                        , label = "Font size"
                        , description = "Both editors; at least 16 px on small and touch screens."
                        , stackOnMobile = False
                        }
                        (Select.view
                            { id = "settings-font-size"
                            , options = List.map (\size -> ( size, String.fromInt size ++ " px" )) Settings.fontSizes
                            , selected = settings.fontSize
                            , onSelect = ChangedFontSize
                            }
                        )
                    , viewSetting
                        { id = "settings-vim-mode"
                        , label = "Vim mode"
                        , description = "Vim key bindings in the editors."
                        , stackOnMobile = False
                        }
                        (Toggle.view
                            { id = "settings-vim-mode"
                            , checked = settings.vimMode
                            , onToggle = ToggledVimMode
                            }
                        )
                    , viewSetting
                        { id = "settings-line-wrapping"
                        , label = "Wrap lines"
                        , description = "Long lines continue below instead of scrolling sideways."
                        , stackOnMobile = False
                        }
                        (Toggle.view
                            { id = "settings-line-wrapping"
                            , checked = settings.lineWrapping
                            , onToggle = ToggledLineWrapping
                            }
                        )
                    ]
                , Html.p [ Attributes.class "text-sm text-ctp-subtext0" ]
                    [ Html.text "Ellie is built on open source software. "
                    , Html.a
                        [ Attributes.href "/licenses"
                        , Attributes.target "_blank"
                        , Attributes.rel "noopener"
                        , Attributes.class "font-medium text-ctp-mauve hover:underline"
                        ]
                        [ Html.text "See the licenses" ]
                    ]
                ]
            ]
        }


{-| Switching between the modes that can be dark keeps the dark flavor.
-}
viewAppearanceModes : Settings.Appearance -> Html Msg
viewAppearanceModes appearance =
    let
        dark =
            Settings.darkFlavor appearance
    in
    Segmented.view
        { name = "appearance"
        , labelledBy = "settings-appearance-label"
        , options =
            [ { value = Settings.System dark, label = "System", icon = Icon.computerDesktopMini }
            , { value = Settings.Light, label = "Light", icon = Icon.sun }
            , { value = Settings.Dark dark, label = "Dark", icon = Icon.moon }
            ]
        , selected = appearance
        , onSelect = ChangedAppearance
        }


{-| Only the modes that can be dark offer a flavor; light is always Latte.
-}
viewFlavors : Settings.Appearance -> List (Html Msg)
viewFlavors appearance =
    let
        viewDarkFlavor description toAppearance dark =
            viewSetting
                { id = "settings-dark-flavor"
                , label = "Dark theme"
                , description = description
                , stackOnMobile = False
                }
                (Select.view
                    { id = "settings-dark-flavor"
                    , options = Settings.darkFlavors
                    , selected = dark
                    , onSelect = toAppearance >> ChangedAppearance
                    }
                )
    in
    case appearance of
        Settings.System dark ->
            [ viewDarkFlavor "When your device is dark." Settings.System dark ]

        Settings.Light ->
            []

        Settings.Dark dark ->
            [ viewDarkFlavor "Catppuccin flavor." Settings.Dark dark ]


viewSettingsGroup : String -> List (Html msg) -> Html msg
viewSettingsGroup title settings =
    Html.section []
        [ viewGroupHeading title
        , Html.div [ Attributes.class "divide-y divide-ctp-surface0" ] settings
        ]


{-| A label and description beside their control; `stackOnMobile` puts wide
controls under the label on small screens.
-}
viewSetting : { id : String, label : String, description : String, stackOnMobile : Bool } -> Html msg -> Html msg
viewSetting { id, label, description, stackOnMobile } control =
    Html.div
        [ Attributes.classList
            [ ( "flex gap-x-6 py-4", True )
            , ( "flex-col gap-y-3 sm:flex-row sm:items-center sm:justify-between", stackOnMobile )
            , ( "items-center justify-between", not stackOnMobile )
            ]
        ]
        [ Html.label [ Attributes.for id, Attributes.id (id ++ "-label"), Attributes.class "flex min-w-0 flex-col" ]
            [ Html.span [ Attributes.class "text-sm/6 font-medium text-ctp-text" ] [ Html.text label ]
            , Html.span [ Attributes.class "text-sm text-ctp-subtext0" ] [ Html.text description ]
            ]
        , Html.div [ Attributes.class "shrink-0" ] [ control ]
        ]
