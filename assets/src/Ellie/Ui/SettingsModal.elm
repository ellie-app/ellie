module Ellie.Ui.SettingsModal exposing (Config, view)

import Ellie.Settings as Settings exposing (Settings)
import Ellie.Ui.GroupHeading as GroupHeading
import Ellie.Ui.Icon as Icon
import Ellie.Ui.Modal as Modal
import Ellie.Ui.Segmented as Segmented
import Ellie.Ui.Select as Select
import Ellie.Ui.Toggle as Toggle
import Html exposing (Html)
import Html.Attributes as Attributes


{-| `onChange` gets all the settings, with the one that changed.
-}
type alias Config msg =
    { settings : Settings
    , onChange : Settings -> msg
    , onClose : msg
    }


view : Config msg -> Html msg
view { settings, onChange, onClose } =
    let
        onAppearance appearance =
            onChange { settings | appearance = appearance }
    in
    Modal.view
        { onClose = Just onClose
        , initialFocusId = Nothing
        , title = "Settings"
        , body =
            [ Html.div [ Attributes.class "space-y-6" ]
                [ viewGroup "Appearance"
                    (viewSetting
                        { id = "settings-appearance"
                        , label = "Mode"
                        , description = "Light, dark, or match your device."
                        , stackOnMobile = True
                        }
                        (viewModes onAppearance settings.appearance)
                        :: viewFlavors onAppearance settings.appearance
                    )
                , viewGroup "Editor"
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
                            , onSelect = \fontSize -> onChange { settings | fontSize = fontSize }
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
                            , onToggle = \vimMode -> onChange { settings | vimMode = vimMode }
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
                            , onToggle = \lineWrapping -> onChange { settings | lineWrapping = lineWrapping }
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
viewModes : (Settings.Appearance -> msg) -> Settings.Appearance -> Html msg
viewModes onSelect appearance =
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
        , onSelect = onSelect
        }


{-| Only the modes that can be dark offer a flavor; light is always Latte.
-}
viewFlavors : (Settings.Appearance -> msg) -> Settings.Appearance -> List (Html msg)
viewFlavors onSelect appearance =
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
                    , onSelect = toAppearance >> onSelect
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


viewGroup : String -> List (Html msg) -> Html msg
viewGroup title settings =
    Html.section []
        [ GroupHeading.view title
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
