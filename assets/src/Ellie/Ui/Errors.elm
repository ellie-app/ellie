module Ellie.Ui.Errors exposing (Config, view, viewCrash)

import Ellie.Report as Report exposing (Chunk(..), Report(..))
import Ellie.Ui.Icon as Icon
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events


{-| With `onJump`, each problem's location is a button that goes to it.
-}
type alias Config msg =
    { onJump : Maybe ({ line : Int, column : Int } -> msg)
    }


view : Config msg -> Report -> Html msg
view config report =
    Html.div [ Attributes.class "space-y-4 p-4" ] <|
        case report of
            CompileErrors _ ->
                List.map (viewProblem config) (Report.problems report)

            GeneralError { title, message } ->
                [ viewEntry title (Html.text "") message ]


viewCrash : String -> Html msg
viewCrash message =
    Html.div [ Attributes.class "p-4" ]
        [ viewEntry "COMPILER CRASHED" (Html.text "") [ Plain message ] ]


viewProblem : Config msg -> Report.Problem -> Html msg
viewProblem config problem =
    let
        start =
            problem.region.start

        label =
            "Line " ++ String.fromInt start.line ++ ", column " ++ String.fromInt start.column

        badge =
            "ml-auto shrink-0 rounded-md bg-ctp-surface0 px-2 py-0.5 text-xs font-medium text-ctp-subtext0"
    in
    viewEntry problem.title
        (case config.onJump of
            Just onJump ->
                Html.button
                    [ Attributes.type_ "button"
                    , Attributes.class badge
                    , Attributes.class "hover:bg-ctp-surface1 hover:text-ctp-text focus-visible:outline-2 focus-visible:outline-ctp-mauve"
                    , Attributes.title "Show in Main.elm"
                    , Events.onClick (onJump start)
                    ]
                    [ Html.text label ]

            Nothing ->
                Html.span [ Attributes.class badge ] [ Html.text label ]
        )
        problem.message


viewEntry : String -> Html msg -> List Chunk -> Html msg
viewEntry title location message =
    Html.section [ Attributes.class "animate-fade-in overflow-hidden rounded-lg bg-ctp-mantle outline outline-ctp-surface0" ]
        [ Html.header [ Attributes.class "flex items-center gap-x-2 border-b border-ctp-surface0 bg-ctp-red/10 px-4 py-2.5" ]
            [ Icon.view [ Icon.class "size-5 shrink-0 text-ctp-red" ] Icon.xCircle
            , Html.h2 [ Attributes.class "font-mono text-sm font-semibold text-ctp-red" ] [ Html.text title ]
            , location
            ]
        , Html.pre [ Attributes.class "overflow-x-auto px-4 py-3 font-mono text-[13px]/relaxed whitespace-pre-wrap text-ctp-text" ]
            (List.map viewChunk message)
        ]


viewChunk : Chunk -> Html msg
viewChunk chunk =
    case chunk of
        Plain string ->
            Html.text string

        Styled style string ->
            Html.span
                [ Attributes.classList
                    [ ( "font-bold", style.bold )
                    , ( "underline", style.underline )
                    , ( Maybe.withDefault "" (Maybe.map colorClass style.color), style.color /= Nothing )
                    ]
                ]
                [ Html.text string ]


{-| elm reports ANSI color names, in upper case for the bright variants.
-}
colorClass : String -> String
colorClass color =
    case String.toLower color of
        "red" ->
            "text-ctp-red"

        "green" ->
            "text-ctp-green"

        "yellow" ->
            "text-ctp-yellow"

        "blue" ->
            "text-ctp-blue"

        "magenta" ->
            "text-ctp-mauve"

        "cyan" ->
            "text-ctp-teal"

        "black" ->
            "text-ctp-overlay1"

        _ ->
            "text-ctp-text"
