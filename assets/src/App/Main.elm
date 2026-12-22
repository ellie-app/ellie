module App.Main exposing (main)

{-| Ellie: programs compile in the browser; projects are saved as revisions
on the server (`/<id>`). The draft being edited and the settings are kept in
localStorage (see index.js).
-}

import App.Page as Page
import App.Page.Editor as Editor
import App.Page.NotFound as NotFound
import App.Route as Route exposing (Route)
import Browser exposing (Document)
import Browser.Navigation as Nav
import Ellie.Revision as Revision exposing (Revision)
import Html exposing (Html)
import Html.Attributes as Attributes
import Http
import Json.Decode as Decode
import Url exposing (Url)


main : Program Decode.Value Model Msg
main =
    Browser.application
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        , onUrlChange = ChangedUrl
        , onUrlRequest = ClickedLink
        }



-- STATE


type alias Model =
    { navKey : Nav.Key
    , flags : Decode.Value
    , page : Page
    }


type Page
    = NotFound
    | Loading String
    | LoadFailed String
    | Editor Editor.Model



-- INITIAL STATE


init : Decode.Value -> Url -> Nav.Key -> ( Model, Cmd Msg )
init flags url navKey =
    let
        model =
            { navKey = navKey
            , flags = flags
            , page = NotFound
            }
    in
    case Route.fromUrl url of
        Nothing ->
            ( model, Cmd.none )

        Just Route.Editor ->
            Editor.init navKey flags Nothing
                |> updateWith Editor EditorMsg model

        Just (Route.Revision id) ->
            ( { model | page = Loading id }, Revision.get id (GotRevision id) )



-- INPUT


type Msg
    = ChangedUrl Url
    | ClickedLink Browser.UrlRequest
    | GotRevision String (Result Http.Error Revision)
    | EditorMsg Editor.Msg



-- TRANSITION


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( msg, model.page ) of
        ( ClickedLink (Browser.Internal url), _ ) ->
            ( model, Nav.pushUrl model.navKey (Url.toString url) )

        ( ClickedLink (Browser.External href), _ ) ->
            ( model, Nav.load href )

        -- Saving moves the editor to its new revision's address without
        -- leaving the page. Any other change of project loads the page
        -- again, so the editor starts from the draft localStorage holds now.
        ( ChangedUrl url, _ ) ->
            if Route.fromUrl url == routeOf model.page then
                ( model, Cmd.none )

            else
                ( model, Nav.load (Url.toString url) )

        ( GotRevision id result, Loading loading ) ->
            if id /= loading then
                ( model, Cmd.none )

            else
                case result of
                    Ok revision ->
                        Editor.init model.navKey model.flags (Just revision)
                            |> updateWith Editor EditorMsg model

                    Err (Http.BadStatus 404) ->
                        ( { model | page = NotFound }, Cmd.none )

                    Err _ ->
                        ( { model | page = LoadFailed id }, Cmd.none )

        ( GotRevision _ _, _ ) ->
            ( model, Cmd.none )

        ( EditorMsg subMsg, Editor editor ) ->
            Editor.update subMsg editor
                |> updateWith Editor EditorMsg model

        ( EditorMsg _, _ ) ->
            ( model, Cmd.none )


updateWith : (subModel -> Page) -> (subMsg -> Msg) -> Model -> ( subModel, Cmd subMsg ) -> ( Model, Cmd Msg )
updateWith toPage toMsg model ( subModel, subCmd ) =
    ( { model | page = toPage subModel }, Cmd.map toMsg subCmd )


routeOf : Page -> Maybe Route
routeOf page =
    case page of
        NotFound ->
            Nothing

        Loading id ->
            Just (Route.Revision id)

        LoadFailed id ->
            Just (Route.Revision id)

        Editor editor ->
            Just (Editor.route editor)


subscriptions : Model -> Sub Msg
subscriptions model =
    case model.page of
        Editor editor ->
            Sub.map EditorMsg (Editor.subscriptions editor)

        _ ->
            Sub.none



-- OUTPUT


view : Model -> Document Msg
view model =
    case model.page of
        NotFound ->
            Page.view NotFound.view

        Loading _ ->
            Page.view (viewMessage "Loading" [ Html.text "Loading the project…" ])

        LoadFailed id ->
            Page.view
                (viewMessage "Couldn’t load"
                    [ Html.text "The project couldn’t be loaded. "
                    , Html.a [ Route.href (Route.Revision id), Attributes.class "font-medium text-ctp-mauve hover:underline" ]
                        [ Html.text "Try again" ]
                    ]
                )

        Editor editor ->
            let
                page =
                    Editor.view editor
            in
            Page.view
                { title = page.title
                , heading = Html.map EditorMsg page.heading
                , actions = List.map (Html.map EditorMsg) page.actions
                , content = Html.map EditorMsg page.content
                }


viewMessage : String -> List (Html msg) -> { title : String, heading : Html msg, actions : List (Html msg), content : Html msg }
viewMessage title message =
    { title = title
    , heading = Html.text ""
    , actions = []
    , content =
        Html.div [ Attributes.class "flex h-full items-center justify-center px-6 text-center" ]
            [ Html.p [ Attributes.class "text-sm text-ctp-subtext0" ] message ]
    }
