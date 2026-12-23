module Ellie.Ui.Shortcuts exposing
    ( Key(..)
    , Modifier(..)
    , Platform(..)
    , Shortcut
    , listen
    , platformDecoder
    , toString
    , viewKey
    , viewKeys
    )

{-| Keyboard shortcuts for the whole page. `listen` renders `<ellie-shortcuts>`
(Shortcuts.js), which catches matching keys on `window` before the editors or
the browser act on them (⌘K, ⌘, …).
-}

import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| macOS and iOS show ⌘ and the other modifier symbols; everything else spells
them out.
-}
type Platform
    = Mac
    | Other


{-| `Command` is ⌘ on a Mac and Ctrl elsewhere.
-}
type Modifier
    = Command
    | Shift
    | Alt


type Key
    = Letter Char
    | Enter
    | Comma


type alias Shortcut =
    { modifiers : List Modifier
    , key : Key
    }


{-| `isMac` from the flags.
-}
platformDecoder : Decoder Platform
platformDecoder =
    Decode.map
        (\isMac ->
            if isMac then
                Mac

            else
                Other
        )
        Decode.bool


{-| The keys to show, in each platform's usual order: ⌥⇧⌘K on a Mac,
Ctrl Shift Alt K elsewhere.
-}
keys : Platform -> Shortcut -> List String
keys platform { modifiers, key } =
    let
        has modifier =
            List.member modifier modifiers

        shown ( modifier, label ) =
            if has modifier then
                Just label

            else
                Nothing
    in
    List.filterMap shown
        (case platform of
            Mac ->
                [ ( Alt, "⌥" ), ( Shift, "⇧" ), ( Command, "⌘" ) ]

            Other ->
                [ ( Command, "Ctrl" ), ( Shift, "Shift" ), ( Alt, "Alt" ) ]
        )
        ++ [ keyLabel platform key ]


{-| For a tooltip: `⌥ ⇧ F`.
-}
toString : Platform -> Shortcut -> String
toString platform shortcut =
    String.join " " (keys platform shortcut)


viewKeys : Platform -> Shortcut -> List (Html msg)
viewKeys platform shortcut =
    List.map viewKey (keys platform shortcut)


viewKey : String -> Html msg
viewKey key =
    Html.kbd [ Attributes.class "min-w-5 rounded border border-ctp-surface1 px-1 text-center font-sans text-xs text-ctp-subtext0" ]
        [ Html.text key ]


keyLabel : Platform -> Key -> String
keyLabel platform key =
    case key of
        Letter char ->
            String.fromChar (Char.toUpper char)

        Enter ->
            if platform == Mac then
                "↵"

            else
                "Enter"

        Comma ->
            ","


listen : List ( Shortcut, msg ) -> Html msg
listen shortcuts =
    Html.node "ellie-shortcuts"
        [ Attributes.property "shortcuts" (Encode.list (encode << Tuple.first) shortcuts)
        , Events.on "shortcut"
            (Decode.at [ "detail", "index" ] Decode.int
                |> Decode.andThen
                    (\index ->
                        case List.drop index shortcuts of
                            ( _, msg ) :: _ ->
                                Decode.succeed msg

                            [] ->
                                Decode.fail "no such shortcut"
                    )
            )
        ]
        []


{-| Matched against `KeyboardEvent.code`, the physical key, so ⌥ combinations
that type a symbol on a Mac still match.
-}
encode : Shortcut -> Encode.Value
encode { modifiers, key } =
    Encode.object
        [ ( "code"
          , Encode.string <|
                case key of
                    Letter char ->
                        "Key" ++ String.fromChar (Char.toUpper char)

                    Enter ->
                        "Enter"

                    Comma ->
                        "Comma"
          )
        , ( "command", Encode.bool (List.member Command modifiers) )
        , ( "shift", Encode.bool (List.member Shift modifiers) )
        , ( "alt", Encode.bool (List.member Alt modifiers) )
        ]
