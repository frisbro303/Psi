module Pages.Settings exposing (Model, Msg, OutMsg(..), default, open, preambleDraft, subscriptions, update, view)

import Context exposing (Context)
import Deck.Settings as Settings exposing (Settings)
import Device exposing (Device)
import Html exposing (Html, div, h3, label, option, select, text)
import Html.Attributes as Attr exposing (class, for, id, selected, type_, value)
import Html.Events exposing (onBlur, onInput)
import Ops.Op exposing (Change, OpKind(..))
import Theme exposing (Theme)
import Typst.Field as Field exposing (Field)
import Typst.Keymap as Keymap
import Typst.Port as Port


type alias Model =
    { settings : Settings
    , typing : Maybe ( Knob, String )
    , preambleDraft : String
    , theme : Theme
    , aiModel : String
    , field : Field
    }


type Knob
    = Retention
    | DailyNewLimit
    | DeferDays


type alias Spec =
    { id : String
    , label : String
    , min : Int
    , max : Int
    , get : Settings -> Int
    , set : Int -> Settings -> Settings
    , op : Int -> OpKind
    }


spec : Knob -> Spec
spec knob =
    case knob of
        Retention ->
            { id = "settings-retention"
            , label = "Desired retention (%)"
            , min = 50
            , max = 99
            , get = .retentionPercent
            , set = \n settings -> { settings | retentionPercent = n }
            , op = SetRetention
            }

        DailyNewLimit ->
            { id = "settings-daily-new-limit"
            , label = "New cards per day"
            , min = 0
            , max = 500
            , get = .dailyNewLimit
            , set = \n settings -> { settings | dailyNewLimit = n }
            , op = SetDailyNewLimit
            }

        DeferDays ->
            { id = "settings-defer-days"
            , label = "Defer by (days)"
            , min = 1
            , max = 60
            , get = .deferDays
            , set = \n settings -> { settings | deferDays = n }
            , op = SetDeferDays
            }


default : Model
default =
    { settings = Settings.default
    , typing = Nothing
    , preambleDraft = ""
    , theme = Theme.System
    , aiModel = Device.default.model
    , field = Field.init preambleFieldId 128
    }


preambleDraft : Model -> String
preambleDraft model =
    model.preambleDraft


open : Context -> Device -> Model -> ( Model, Cmd Msg )
open context device model =
    let
        newModel =
            { model
                | settings = context.settings
                , typing = Nothing
                , preambleDraft = context.preamble
                , theme = device.theme
                , aiModel = device.model
            }

        ( field, highlightCmd ) =
            Field.highlight context.preamble model.field
    in
    ( { newModel | field = field }, highlightCmd )


preambleFieldId : String
preambleFieldId =
    "settings-preamble"


type Msg
    = Typed Knob String
    | Left Knob
    | ThemeChanged String
    | AiModelChanged String
    | PreambleChanged String
    | FieldMsg Field.Msg
    | KeyOutcome Keymap.Outcome


type OutMsg
    = NoOutMsg
    | Record Change
    | ThemeChosen Theme
    | AiModelChosen String


update : Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update msg model =
    case msg of
        Typed knob raw ->
            ( { model | typing = Just ( knob, raw ) }, Cmd.none, NoOutMsg )

        Left knob ->
            let
                { min, max, get, set, op } =
                    spec knob

                was =
                    get model.settings

                n =
                    case model.typing of
                        Just ( typed, raw ) ->
                            if typed == knob then
                                String.toInt raw |> Maybe.map (clamp min max) |> Maybe.withDefault was

                            else
                                was

                        Nothing ->
                            was
            in
            ( { model | settings = set n model.settings, typing = Nothing }
            , Cmd.none
            , if n == was then
                NoOutMsg

              else
                Record (always (op n))
            )

        ThemeChanged raw ->
            let
                newModel =
                    { model | theme = Theme.fromString raw }
            in
            ( newModel, Cmd.none, ThemeChosen newModel.theme )

        AiModelChanged model_ ->
            ( { model | aiModel = model_ }, Cmd.none, AiModelChosen model_ )

        PreambleChanged text_ ->
            let
                ( field, highlightCmd ) =
                    Field.highlight text_ model.field
            in
            ( { model | preambleDraft = text_, field = field }, highlightCmd, NoOutMsg )

        KeyOutcome outcome ->
            case outcome of
                Keymap.PassThrough ->
                    ( model, Cmd.none, NoOutMsg )

                Keymap.Blur ->
                    ( model, Port.blurField preambleFieldId, NoOutMsg )

                Keymap.Chain ->
                    ( model, Cmd.none, NoOutMsg )

                Keymap.Replace edit ->
                    ( model, Port.applyEdit preambleFieldId edit, NoOutMsg )

        FieldMsg fieldMsg ->
            ( { model | field = Field.update fieldMsg model.field }, Cmd.none, NoOutMsg )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.map FieldMsg (Field.subscriptions model.field)


view : Model -> Html Msg
view model =
    div [ class "settings-sections" ]
        [ settingsSection "Review" (List.map (knobField model) [ Retention, DailyNewLimit, DeferDays ])
        , settingsSection "Appearance"
            [ div [ class "settings-field" ]
                [ label [ for "settings-theme" ] [ text "Theme" ]
                , select
                    [ id "settings-theme"
                    , class "auth-input"
                    , onInput ThemeChanged
                    ]
                    [ option [ value "system", selected (model.theme == Theme.System) ] [ text "System" ]
                    , option [ value "light", selected (model.theme == Theme.Light) ] [ text "Light" ]
                    , option [ value "dark", selected (model.theme == Theme.Dark) ] [ text "Dark" ]
                    , option [ value "live", selected (model.theme == Theme.Live) ] [ text "Live's theme - A theme dedicated to my beloved girlfriend" ]
                    ]
                ]
            ]
        , settingsSection "AI"
            [ div [ class "settings-field" ]
                [ label [ for "settings-ai-model" ] [ text "Model" ]
                , select
                    [ id "settings-ai-model"
                    , class "auth-input"
                    , onInput AiModelChanged
                    ]
                    (List.map
                        (\( value_, name ) -> option [ value value_, selected (model.aiModel == value_) ] [ text name ])
                        [ ( "qwen3-4b-instruct", "Qwen3 4B Instruct (2.5 GB)" )
                        , ( "qwen3-4b-thinking", "Qwen3 4B Thinking (2.5 GB, slower)" )
                        , ( "qwen3-8b", "Qwen3 8B (5 GB, slowest)" )
                        ]
                    )
                ]
            ]
        , settingsSection "Typst"
            [ div [ class "settings-field" ]
                [ label [ for preambleFieldId ] [ text "Preamble" ]
                , div [ class "settings-preamble-wrap" ]
                    [ Field.view FieldMsg
                        "Typst preamble"
                        model.preambleDraft
                        [ onInput PreambleChanged, Keymap.onKeyDown False KeyOutcome ]
                        model.field
                    ]
                ]
            ]
        ]


knobField : Model -> Knob -> Html Msg
knobField model knob =
    let
        knobSpec =
            spec knob

        shown =
            case model.typing of
                Just ( typed, raw ) ->
                    if typed == knob then
                        raw

                    else
                        String.fromInt (knobSpec.get model.settings)

                Nothing ->
                    String.fromInt (knobSpec.get model.settings)
    in
    div [ class "settings-field" ]
        [ label [ for knobSpec.id ] [ text knobSpec.label ]
        , Html.input
            [ id knobSpec.id
            , class "auth-input"
            , type_ "number"
            , Attr.min (String.fromInt knobSpec.min)
            , Attr.max (String.fromInt knobSpec.max)
            , value shown
            , onInput (Typed knob)
            , onBlur (Left knob)
            ]
            []
        ]


settingsSection : String -> List (Html Msg) -> Html Msg
settingsSection title fields =
    div [ class "settings-section" ]
        [ h3 [ class "history-heading" ] [ text title ]
        , div [ class "settings-fields" ] fields
        ]
