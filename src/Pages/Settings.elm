module Pages.Settings exposing (Model, Msg, OutMsg(..), default, open, preambleDraft, subscriptions, update, view)

import Context exposing (Context)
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
    { retentionPercent : Int
    , retentionInput : String
    , dailyNewLimit : Int
    , dailyNewLimitInput : String
    , deferDays : Int
    , deferDaysInput : String
    , preambleDraft : String
    , theme : Theme
    , field : Field
    }


default : Model
default =
    { retentionPercent = 90
    , retentionInput = "90"
    , dailyNewLimit = 20
    , dailyNewLimitInput = "20"
    , deferDays = 2
    , deferDaysInput = "2"
    , preambleDraft = ""
    , theme = Theme.System
    , field = Field.init preambleFieldId 128
    }


preambleDraft : Model -> String
preambleDraft model =
    model.preambleDraft


open : Context -> Device -> Model -> ( Model, Cmd Msg )
open context device model =
    let
        settings =
            context.settings

        newModel =
            { model
                | retentionPercent = settings.retentionPercent
                , retentionInput = String.fromInt settings.retentionPercent
                , dailyNewLimit = settings.dailyNewLimit
                , dailyNewLimitInput = String.fromInt settings.dailyNewLimit
                , deferDays = settings.deferDays
                , deferDaysInput = String.fromInt settings.deferDays
                , preambleDraft = context.preamble
                , theme = device.theme
            }

        ( field, highlightCmd ) =
            Field.highlight context.preamble model.field
    in
    ( { newModel | field = field }, highlightCmd )


preambleFieldId : String
preambleFieldId =
    "settings-preamble"


type Msg
    = RetentionChanged String
    | RetentionBlurred
    | DailyNewLimitChanged String
    | DailyNewLimitBlurred
    | DeferDaysChanged String
    | DeferDaysBlurred
    | ThemeChanged String
    | PreambleChanged String
    | FieldMsg Field.Msg
    | KeyOutcome Keymap.Outcome


type OutMsg
    = NoOutMsg
    | Record Change
    | ThemeChosen Theme


update : Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update msg model =
    case msg of
        RetentionChanged raw ->
            ( { model | retentionInput = raw }, Cmd.none, NoOutMsg )

        RetentionBlurred ->
            let
                percent =
                    String.toInt model.retentionInput
                        |> Maybe.map (clamp 50 99)
                        |> Maybe.withDefault model.retentionPercent

                newModel =
                    { model | retentionPercent = percent, retentionInput = String.fromInt percent }
            in
            ( newModel, Cmd.none, committed model.retentionPercent percent SetRetention )

        DailyNewLimitChanged raw ->
            ( { model | dailyNewLimitInput = raw }, Cmd.none, NoOutMsg )

        DailyNewLimitBlurred ->
            let
                n =
                    String.toInt model.dailyNewLimitInput
                        |> Maybe.map (clamp 0 500)
                        |> Maybe.withDefault model.dailyNewLimit

                newModel =
                    { model | dailyNewLimit = n, dailyNewLimitInput = String.fromInt n }
            in
            ( newModel, Cmd.none, committed model.dailyNewLimit n SetDailyNewLimit )

        DeferDaysChanged raw ->
            ( { model | deferDaysInput = raw }, Cmd.none, NoOutMsg )

        DeferDaysBlurred ->
            let
                n =
                    String.toInt model.deferDaysInput
                        |> Maybe.map (clamp 1 60)
                        |> Maybe.withDefault model.deferDays

                newModel =
                    { model | deferDays = n, deferDaysInput = String.fromInt n }
            in
            ( newModel, Cmd.none, committed model.deferDays n SetDeferDays )

        ThemeChanged raw ->
            let
                newModel =
                    { model | theme = Theme.fromString raw }
            in
            ( newModel, Cmd.none, ThemeChosen newModel.theme )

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


committed : Int -> Int -> (Int -> OpKind) -> OutMsg
committed was now setting =
    if now == was then
        NoOutMsg

    else
        Record (always (setting now))


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.map FieldMsg (Field.subscriptions model.field)


view : Model -> Html Msg
view model =
    div [ class "settings-sections" ]
        [ settingsSection "Review"
            [ div [ class "settings-field" ]
                [ label [ for "settings-retention" ] [ text "Desired retention (%)" ]
                , Html.input
                    [ id "settings-retention"
                    , class "auth-input"
                    , type_ "number"
                    , Attr.min "50"
                    , Attr.max "99"
                    , value model.retentionInput
                    , onInput RetentionChanged
                    , onBlur RetentionBlurred
                    ]
                    []
                ]
            , div [ class "settings-field" ]
                [ label [ for "settings-daily-new-limit" ] [ text "New cards per day" ]
                , Html.input
                    [ id "settings-daily-new-limit"
                    , class "auth-input"
                    , type_ "number"
                    , Attr.min "0"
                    , Attr.max "500"
                    , value model.dailyNewLimitInput
                    , onInput DailyNewLimitChanged
                    , onBlur DailyNewLimitBlurred
                    ]
                    []
                ]
            , div [ class "settings-field" ]
                [ label [ for "settings-defer-days" ] [ text "Defer by (days)" ]
                , Html.input
                    [ id "settings-defer-days"
                    , class "auth-input"
                    , type_ "number"
                    , Attr.min "1"
                    , Attr.max "60"
                    , value model.deferDaysInput
                    , onInput DeferDaysChanged
                    , onBlur DeferDaysBlurred
                    ]
                    []
                ]
            ]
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
                    ]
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


settingsSection : String -> List (Html Msg) -> Html Msg
settingsSection title fields =
    div [ class "settings-section" ]
        [ h3 [ class "history-heading" ] [ text title ]
        , div [ class "settings-fields" ] fields
        ]
