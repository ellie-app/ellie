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
import Ellie.Ui.Embed as Embed
import Ellie.Ui.EmptyState as EmptyState
import Ellie.Ui.Errors as Errors
import Ellie.Ui.GroupHeading as GroupHeading
import Ellie.Ui.Icon as Icon exposing (Icon)
import Ellie.Ui.InlineField as InlineField
import Ellie.Ui.Logs as Logs
import Ellie.Ui.MissingPackages as MissingPackages
import Ellie.Ui.Output as Output
import Ellie.Ui.PackagesModal as PackagesModal
import Ellie.Ui.Panel as Panel
import Ellie.Ui.SettingsModal as SettingsModal
import Ellie.Ui.Shortcuts as Shortcuts exposing (Platform, Shortcut)
import Ellie.Ui.SplitPane as SplitPane
import Ellie.Ui.Tabs as Tabs
import Ellie.Zip as Zip
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events
import Html.Keyed
import Http
import Json.Decode as Decode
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
    , catalog : PackageCatalog.Status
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


{-| A compile that needs packages Ellie doesn't have yet downloads them first.
-}
type Status
    = DownloadingPackages
    | Compiling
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
    | CommandPalette CommandPalette.State
    | PackagesModal PackagesDialog


{-| `removed` lists what was removed while the dialog is open, so each can be
put back.
-}
type alias PackagesDialog =
    { query : String
    , removed : List Package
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
      , elmJson = Maybe.map .elmJson revision
      , saving = NotSaving
      , downloading = NotDownloading
      , pendingCompiles = 1
      , copied = Nothing
      , title = draft.title
      , elmCode = draft.elm
      , packages = draft.packages
      , available = []
      , symbol = Nothing
      , catalog = PackageCatalog.NotLoaded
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
    , Compiler.compile { elm = draft.elm, packages = draft.packages, elmJson = Maybe.map .elmJson revision }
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
    | GotSaved { project : Draft, elmJson : String } (Result Http.Error String)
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
    | ChangedPalette CommandPalette.Msg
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
    | ChangedSettings Settings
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

        GotSaved { project, elmJson } (Ok id) ->
            let
                saved =
                    { model | saving = NotSaving, revision = Just { id = id, project = project, elmJson = elmJson } }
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

        GotOutcome Compiler.Downloading ->
            ( { model | status = DownloadingPackages }, Cmd.none )

        GotOutcome (Compiler.Project elmJson) ->
            let
                resolved =
                    usePackagesOf elmJson { model | elmJson = Just elmJson, status = Compiling }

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
                    ( { model | modal = CommandPalette CommandPalette.init }, Cmd.none )

        ClickedCommands ->
            ( { model | modal = CommandPalette CommandPalette.init }, Cmd.none )

        ChangedPalette change ->
            case model.modal of
                CommandPalette palette ->
                    let
                        ( changed, scrolling ) =
                            CommandPalette.update (commands model) change palette
                    in
                    ( { model | modal = CommandPalette changed }, Cmd.map ChangedPalette scrolling )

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
            ( { model | catalog = PackageCatalog.Loaded catalog }, Cmd.none )

        GotCatalog (Err _) ->
            ( { model | catalog = PackageCatalog.Failed }, Cmd.none )

        ClickedRetryCatalog ->
            loadCatalog { model | catalog = PackageCatalog.NotLoaded }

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

        ChangedSettings settings ->
            ( { model | settings = settings }, Settings.save settings )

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
    , Compiler.compile { elm = elm, packages = packages, elmJson = model.elmJson }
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
        saved =
            { project = toDraft model, elmJson = elmJson }
    in
    ( { model | saving = Posting }
    , Revision.create saved (GotSaved saved)
    )


{-| Whatever is in the editors now, saved or not.
-}
download : String -> Model -> ( Model, Cmd Msg )
download elmJson model =
    ( { model | downloading = NotDownloading }
    , Zip.download { project = toDraft model, elmJson = elmJson }
    )


{-| The project's last elm.json, if it's for its current packages: the one it was
saved with, or the last one the compiler built.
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

        upgradeDraft draft =
            { draft | packages = List.map upgrade draft.packages }

        upgradeRevision revision =
            { revision | project = upgradeDraft revision.project }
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

        Http.BadStatus 429 ->
            "You’ve saved a lot in a short time. You can save again in ten minutes."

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


{-| The first time the packages dialog opens, or to try again.
-}
loadCatalog : Model -> ( Model, Cmd Msg )
loadCatalog model =
    case model.catalog of
        PackageCatalog.NotLoaded ->
            ( { model | catalog = PackageCatalog.Loading }, PackageCatalog.fetch GotCatalog )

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
            Embed.code origin revision


titleId : String
titleId =
    "project-title"


{-| What a project without a title is called.
-}
untitled : String
untitled =
    "Untitled"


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
                (command "Settings" label icon Nothing [ "theme", "appearance", "color" ] (ChangedSettings { settings | appearance = value }))

        flavor ( value, name ) =
            case settings.appearance of
                Settings.Light ->
                    Nothing

                Settings.System current ->
                    when (current /= value)
                        (command "Settings" ("Use " ++ name ++ " when dark") Icon.moon Nothing [ "catppuccin", "theme", "flavor" ] (ChangedSettings { settings | appearance = Settings.System value }))

                Settings.Dark current ->
                    when (current /= value)
                        (command "Settings" ("Use " ++ name) Icon.moon Nothing [ "catppuccin", "theme", "flavor" ] (ChangedSettings { settings | appearance = Settings.Dark value }))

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
                    command "Settings" "Turn off vim mode" Icon.codeBracketSquare Nothing [ "keys", "bindings" ] (ChangedSettings { settings | vimMode = False })

                 else
                    command "Settings" "Turn on vim mode" Icon.codeBracketSquare Nothing [ "keys", "bindings" ] (ChangedSettings { settings | vimMode = True })
               , if settings.lineWrapping then
                    command "Settings" "Turn off line wrapping" Icon.bars3BottomLeft Nothing [ "wrap", "lines" ] (ChangedSettings { settings | lineWrapping = False })

                 else
                    command "Settings" "Turn on line wrapping" Icon.bars3BottomLeft Nothing [ "wrap", "lines" ] (ChangedSettings { settings | lineWrapping = True })
               , Maybe.andThen (\size -> command "Settings" ("Increase the font size to " ++ String.fromInt size ++ " px") Icon.magnifyingGlassPlus Nothing [ "bigger", "zoom", "text" ] (ChangedSettings { settings | fontSize = size })) larger
               , Maybe.andThen (\size -> command "Settings" ("Decrease the font size to " ++ String.fromInt size ++ " px") Icon.magnifyingGlassMinus Nothing [ "smaller", "zoom", "text" ] (ChangedSettings { settings | fontSize = size })) smaller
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



-- OUTPUT


view : Model -> { title : String, heading : Html Msg, actions : List (Html Msg), content : Html Msg }
view model =
    { title =
        if String.isEmpty (String.trim model.title) then
            untitled

        else
            String.trim model.title
    , heading =
        Html.div [ Attributes.class "flex min-w-0 items-center gap-x-3" ]
            [ InlineField.view
                { id = titleId
                , value = model.title
                , placeholder = untitled
                , label = "Project name"
                , maxLength = 100
                , onInput = ChangedTitle
                , onEnter = PressedTitleEnter
                }
            , viewSave model
            ]
    , actions =
        [ Html.div [ Attributes.class "hidden md:block" ] [ viewStatus { compact = False } model.status ]
        , viewPackagesButton (List.length model.packages)

        -- Phones have room for either this or the settings.
        , Html.div [ Attributes.class "max-sm:hidden" ] [ viewCommandsButton model.platform ]
        , Html.div [ Attributes.class "flex max-sm:order-last" ]
            [ Button.view
                { style = Button.Primary
                , label = "Compile"
                , icon =
                    Just
                        (if isCompiling model.status then
                            Icon.spinner

                         else
                            Icon.play
                        )
                , title = Just ("Compile (" ++ Shortcuts.toString model.platform compileShortcut ++ ")")
                , disabled = isCompiling model.status
                , compact = True
                , onClick = ClickedCompile
                }
            ]
        , Button.iconOnly { label = "Settings", icon = Icon.cog, onClick = ClickedSettings }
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
                    SettingsModal.view
                        { settings = model.settings
                        , onChange = ChangedSettings
                        , onClose = ClosedModal
                        }

                PackagesModal { query, removed } ->
                    PackagesModal.view
                        { query = query
                        , installed = model.packages
                        , removed = removed
                        , catalog = model.catalog
                        , onQuery = ChangedPackageQuery
                        , onAdd = ClickedAddPackage
                        , onRemove = ClickedRemovePackage
                        , onRetry = ClickedRetryCatalog
                        , onClose = ClosedModal
                        }

                CommandPalette palette ->
                    CommandPalette.view
                        { commands = commands model
                        , platform = model.platform
                        , onChange = ChangedPalette
                        , onRun = RanCommand
                        , onClose = ClosedModal
                        }
                        palette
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
            (Shortcuts.viewKeys platform paletteShortcut)
        ]


{-| Beside the title, since it acts on the project: Save while there are
changes, Saved with a Copy link button once there aren't. Narrow screens show
the icons only.
-}
viewSave : Model -> Html Msg
viewSave model =
    let
        quiet =
            "inline-flex shrink-0 items-center gap-x-1 rounded-md px-1.5 py-1 text-xs font-medium focus-visible:outline-2 focus-visible:outline-ctp-mauve"

        label text =
            Html.span [ Attributes.class "max-lg:sr-only" ] [ Html.text text ]

        icon i =
            Icon.view [ Icon.class "size-4 shrink-0" ] i

        -- Narrow screens have this in the Share tab.
        withTerms button =
            Html.div [ Attributes.class "flex shrink-0 items-center gap-x-1" ]
                [ button
                , Html.p [ Attributes.class "text-xs text-ctp-subtext0 max-xl:w-28 max-xl:text-[0.6875rem]/3.5 max-lg:hidden" ] viewAgreement
                ]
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
                withTerms <|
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
                withTerms <|
                    Html.button
                        [ Attributes.type_ "button"
                        , Attributes.class (quiet ++ " text-ctp-mauve hover:bg-ctp-surface0")
                        , Attributes.title ("Save a new revision (" ++ Shortcuts.toString model.platform saveShortcut ++ ")")
                        , Html.Events.onClick ClickedSave
                        ]
                        [ icon Icon.cloudArrowUp, label "Save" ]


isCompiling : Status -> Bool
isCompiling status =
    status == DownloadingPackages || status == Compiling


{-| `compact` drops the words that only repeat what the color says, for the
narrow output header on phones.
-}
viewStatus : { compact : Bool } -> Status -> Html msg
viewStatus { compact } status =
    case status of
        DownloadingPackages ->
            Badge.view
                { color = Badge.Yellow
                , label =
                    if compact then
                        "Downloading…"

                    else
                        "Downloading packages…"
                }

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
        viewPanel editor =
            Panel.view
                { header = editorHeader model editor
                , isOpen = model.collapsedEditor /= Just editor
                , onToggle = ClickedEditorHeader editor
                , content = viewEditor model editor
                }
    in
    SplitPane.view
        { direction = SplitPane.Vertical
        , ratio = model.editorsRatio
        , originalRatio = 0.75
        , minSize = { first = Panel.headerHeight, second = Panel.headerHeight }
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
        , first = viewPanel ElmEditor
        , second = viewPanel HtmlEditor
        }


editorHeader : Model -> Editor -> Panel.Header Msg
editorHeader model editor =
    case editor of
        ElmEditor ->
            Panel.Title
                { icon = Icon.elm
                , label = fileName model
                , aside = viewFormatting { compact = model.layout == Stacked } model.formatting
                , actions =
                    -- Phones have no commands to format with.
                    if model.layout == Stacked && model.expanded == EditorSection ElmEditor then
                        [ viewFormatButton ]

                    else
                        []
                }

        HtmlEditor ->
            Panel.Title { icon = Icon.codeBracket, label = "index.html", aside = [], actions = [] }


{-| `Main.elm`, or whatever the program's module is called.
-}
fileName : Model -> String
fileName model =
    String.dropLeft (String.length "src/") (Source.path model.elmCode)


viewFormatButton : Html Msg
viewFormatButton =
    Html.button
        [ Attributes.type_ "button"
        , Attributes.class "flex h-8 items-center gap-x-1 rounded-md px-2 text-xs font-medium text-ctp-subtext0 hover:bg-ctp-surface0 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve"
        , Html.Events.onClick ClickedFormat
        ]
        [ Icon.view [ Icon.class "size-4" ] Icon.sparkles
        , Html.text "Format"
        ]


{-| `compact` drops the words that only repeat what the button beside it says.
-}
viewFormatting : { compact : Bool } -> Formatting -> List (Html msg)
viewFormatting { compact } formatting =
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
                [ Html.text
                    (if compact then
                        message

                     else
                        "Can’t format: " ++ message
                    )
                ]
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
                        , problems =
                            case model.status of
                                Failed report ->
                                    Report.problems report

                                _ ->
                                    []
                        , fontSize = model.settings.fontSize
                        , vimMode = model.settings.vimMode
                        , lineWrapping = model.settings.lineWrapping
                        , onChange = Just ChangedElm
                        , onSymbol = Just MovedCursor
                        , jump = Nothing
                        }
                    ]
                , CodeEditor.viewSymbol model.symbol
                ]

        HtmlEditor ->
            CodeEditor.view
                { value = model.htmlCode
                , mode = CodeEditor.Html
                , problems = []
                , fontSize = model.settings.fontSize
                , vimMode = model.settings.vimMode
                , lineWrapping = model.settings.lineWrapping
                , onChange = Just ChangedHtml
                , onSymbol = Nothing
                , jump = Nothing
                }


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


{-| The program's output, debugger and logs, and sharing the project. The
others take over the output pane while the program keeps running underneath.
-}
viewOutputTabs : Model -> Html Msg
viewOutputTabs model =
    Tabs.view
        { tabs =
            [ { value = ProgramTab, icon = Icon.computerDesktop, label = "Output", count = Nothing }
            , { value = DebuggerTab, icon = Icon.bugAnt, label = "Debug", count = Nothing }
            , { value = LogsTab, icon = Icon.commandLine, label = "Logs", count = Just (List.length model.logs) }
            , { value = ShareTab, icon = Icon.share, label = "Share", count = Nothing }
            ]
        , selected = model.outputTab
        , onSelect = ClickedOutputTab
        }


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
                    EmptyState.view
                        { icon = Icon.arrowPath
                        , title = "This program isn’t running"
                        , description = "It froze the page last time, probably with an endless loop. Compile to run it again."
                        }

                else
                    Html.div [ Attributes.class "flex h-full flex-col items-center justify-center gap-y-3 text-sm text-ctp-subtext0" ]
                        [ Icon.view [ Icon.class "size-6 text-ctp-mauve" ] Icon.spinner
                        , Html.text
                            (if model.status == DownloadingPackages then
                                "Downloading packages…"

                             else
                                "Loading the compiler…"
                            )
                        ]
        , viewProblems model
        , case model.outputTab of
            LogsTab ->
                viewOver
                    [ Logs.view
                        { logs = model.logs
                        , filter = model.logFilter
                        , onFilter = ChangedLogFilter
                        , onClear = ClickedClearLogs
                        }
                    ]

            ShareTab ->
                viewOver [ viewShare model ]

            ProgramTab ->
                Html.text ""

            DebuggerTab ->
                Html.text ""
        ]


{-| Over the program, which keeps running underneath.
-}
viewOver : List (Html msg) -> Html msg
viewOver =
    Html.div [ Attributes.class "absolute inset-0 overflow-auto overscroll-contain bg-ctp-base" ]


{-| Until the program's debugger loads, or for as long as it runs if it has
none.
-}
viewNoDebugger : Html msg
viewNoDebugger =
    viewOver
        [ Html.div [ Attributes.class "h-full animate-fade-in-late" ]
            [ EmptyState.view
                { icon = Icon.bugAnt
                , title = "No debugger yet"
                , description = "It opens here when the program starts, if it’s a Browser.sandbox, element, document or application."
                }
            ]
        ]


{-| The output's tabs are its header: choosing one also opens it.
-}
viewStacked : Model -> Html Msg
viewStacked model =
    let
        editorPanel editor =
            { value = EditorSection editor
            , header = editorHeader model editor
            , content = viewEditor model editor
            }
    in
    Panel.viewStacked
        { panels =
            [ editorPanel ElmEditor
            , editorPanel HtmlEditor
            , { value = OutputSection
              , header =
                    Panel.Controls
                        { label = "Output"
                        , controls = viewOutputTabs model
                        , aside = [ viewStatus { compact = True } model.status ]
                        }
              , content = viewOutput model
              }
            ]
        , expanded = model.expanded
        , onExpand = ClickedSection
        }


viewProblems : Model -> Html Msg
viewProblems model =
    case model.status of
        Failed report ->
            viewOver
                [ MissingPackages.view
                    { elm = model.elmCode
                    , packages = model.packages
                    , available = model.available
                    , onAdd = ClickedAddMissingPackages
                    }
                , Errors.view { onJump = Nothing } report
                ]

        Crashed message ->
            viewOver [ Errors.viewCrash message ]

        _ ->
            Html.text ""


{-| Taking the project elsewhere: a zip of what's in the editors now, and the
link and embed of the last saved revision.
-}
viewShare : Model -> Html Msg
viewShare model =
    let
        section heading content =
            Html.section [ Attributes.class "space-y-2" ] (GroupHeading.view heading :: content)

        copyField revision copyable label =
            CopyText.view
                { text = copyText model.origin revision copyable
                , label = label
                , copied = model.copied == Just copyable
                , onCopy = ClickedCopy copyable
                }
    in
    Html.div [ Attributes.class "@container" ]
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
                            , section "Preview" [ Embed.view revision ]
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


viewAgreement : List (Html msg)
viewAgreement =
    [ Html.text "By saving, you agree to the "
    , Html.a
        [ Attributes.href "/terms"
        , Attributes.target "_blank"
        , Attributes.rel "noopener"
        , Attributes.class "font-medium text-ctp-mauve hover:underline"
        ]
        [ Html.text "terms" ]
    , Html.text "."
    ]


viewSavePrompt : Saving -> String -> Html Msg
viewSavePrompt saving prompt =
    viewShareAction
        { description =
            Html.text (prompt ++ " ") :: viewAgreement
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
