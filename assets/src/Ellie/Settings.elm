port module Ellie.Settings exposing
    ( Appearance(..)
    , DarkFlavor
    , Settings
    , darkFlavor
    , darkFlavors
    , decoder
    , default
    , fontSizes
    , save
    )

{-| Preferences, kept in localStorage. Theme.js puts the Catppuccin flavor the
appearance resolves to on `<html>`.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode


type alias Settings =
    { appearance : Appearance
    , fontSize : Int
    , vimMode : Bool
    , lineWrapping : Bool
    }


{-| Light is always Catppuccin Latte, the only light flavor, so only the modes
that can be dark carry a flavor. `System` follows the operating system between
Latte and its dark flavor.
-}
type Appearance
    = System DarkFlavor
    | Light
    | Dark DarkFlavor


type DarkFlavor
    = Frappe
    | Macchiato
    | Mocha


default : Settings
default =
    { appearance = System Mocha
    , fontSize = 14
    , vimMode = False
    , lineWrapping = False
    }


fontSizes : List Int
fontSizes =
    [ 12, 13, 14, 15, 16, 18, 20 ]


darkFlavors : List ( DarkFlavor, String )
darkFlavors =
    [ ( Mocha, "Mocha" )
    , ( Macchiato, "Macchiato" )
    , ( Frappe, "Frappé" )
    ]


{-| The dark flavor this appearance uses, or the one switching to a dark mode
starts with.
-}
darkFlavor : Appearance -> DarkFlavor
darkFlavor appearance =
    case appearance of
        System dark ->
            dark

        Light ->
            Mocha

        Dark dark ->
            dark



-- JSON


port saveSettings : Encode.Value -> Cmd msg


save : Settings -> Cmd msg
save settings =
    saveSettings <|
        Encode.object
            [ ( "appearance", encodeAppearance settings.appearance )
            , ( "fontSize", Encode.int settings.fontSize )
            , ( "vimMode", Encode.bool settings.vimMode )
            , ( "lineWrapping", Encode.bool settings.lineWrapping )
            ]


{-| Flavor names match the class names in @catppuccin/tailwindcss.
-}
encodeAppearance : Appearance -> Encode.Value
encodeAppearance appearance =
    Encode.object <|
        case appearance of
            System dark ->
                [ ( "mode", Encode.string "system" )
                , ( "dark", Encode.string (darkFlavorToString dark) )
                ]

            Light ->
                [ ( "mode", Encode.string "light" ) ]

            Dark dark ->
                [ ( "mode", Encode.string "dark" )
                , ( "dark", Encode.string (darkFlavorToString dark) )
                ]


darkFlavorToString : DarkFlavor -> String
darkFlavorToString flavor =
    case flavor of
        Frappe ->
            "frappe"

        Macchiato ->
            "macchiato"

        Mocha ->
            "mocha"


{-| Missing or unknown fields fall back to their defaults.
-}
decoder : Decoder Settings
decoder =
    Decode.succeed Settings
        |> withDefault "appearance" appearanceDecoder default.appearance
        |> withDefault "fontSize" Decode.int default.fontSize
        |> withDefault "vimMode" Decode.bool default.vimMode
        |> withDefault "lineWrapping" Decode.bool default.lineWrapping


appearanceDecoder : Decoder Appearance
appearanceDecoder =
    let
        dark =
            Decode.field "dark" (enum (List.map Tuple.first darkFlavors) darkFlavorToString)
    in
    Decode.field "mode" Decode.string
        |> Decode.andThen
            (\mode ->
                case mode of
                    "system" ->
                        Decode.map System dark

                    "light" ->
                        Decode.succeed Light

                    "dark" ->
                        Decode.map Dark dark

                    _ ->
                        Decode.fail ("unknown appearance " ++ mode)
            )


{-| Like `Pipeline.optional`, but a value this version can't read (a theme
that no longer exists, say) also falls back, instead of failing every setting.
-}
withDefault : String -> Decoder a -> a -> Decoder (a -> b) -> Decoder b
withDefault key field fallback =
    Pipeline.custom (Decode.oneOf [ Decode.field key field, Decode.succeed fallback ])


enum : List a -> (a -> String) -> Decoder a
enum values toString =
    Decode.string
        |> Decode.andThen
            (\string ->
                case List.filter (\value -> toString value == string) values of
                    value :: _ ->
                        Decode.succeed value

                    [] ->
                        Decode.fail ("unknown value " ++ string)
            )
