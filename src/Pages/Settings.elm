module Pages.Settings exposing (Model, Msg, OutMsg(..), default, open, preambleDraft, subscriptions, update, view)

import Browser.Events
import Context exposing (Context)
import Device exposing (Device)
import Html exposing (Html, div, h3, label, option, select, text, textarea)
import Html.Attributes as Attr exposing (attribute, class, for, id, placeholder, selected, spellcheck, style, type_, value)
import Html.Events exposing (on, onBlur, onInput, preventDefaultOn)
import Json.Decode as Decode
import Ops.Op exposing (Change, OpKind(..))
import Theme exposing (Theme)
import Typst.Highlight as Highlight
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
    , highlightTree : Maybe Highlight.Node
    , highlightSeq : Int
    , fieldHeight : Float
    , drag : Maybe Drag
    , scrollTop : Float
    }


type alias Drag =
    { startY : Float
    , startHeight : Float
    }


defaultFieldHeight : Float
defaultFieldHeight =
    128


minFieldHeight : Float
minFieldHeight =
    64


maxFieldHeight : Float
maxFieldHeight =
    480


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
    , highlightTree = Nothing
    , highlightSeq = 0
    , fieldHeight = defaultFieldHeight
    , drag = Nothing
    , scrollTop = 0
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
                , highlightSeq = model.highlightSeq + 1
            }
    in
    ( newModel, Port.highlightTypst (preambleRequestId newModel.highlightSeq) context.preamble )


preambleFieldId : String
preambleFieldId =
    "settings-preamble"


preambleRequestId : Int -> String
preambleRequestId seq =
    preambleFieldId ++ "#" ++ String.fromInt seq


type Msg
    = RetentionChanged String
    | RetentionBlurred
    | DailyNewLimitChanged String
    | DailyNewLimitBlurred
    | DeferDaysChanged String
    | DeferDaysBlurred
    | ThemeChanged String
    | PreambleChanged String
    | GotHighlightTree String Decode.Value
    | HandlePressed Float
    | HandleDragged Float
    | HandleReleased
    | Scrolled Float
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
                newModel =
                    { model | preambleDraft = text_, highlightSeq = model.highlightSeq + 1 }
            in
            ( newModel, Port.highlightTypst (preambleRequestId newModel.highlightSeq) text_, NoOutMsg )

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

        GotHighlightTree requestId value ->
            if requestId /= preambleRequestId model.highlightSeq then
                ( model, Cmd.none, NoOutMsg )

            else
                ( { model | highlightTree = Decode.decodeValue Highlight.decoder value |> Result.toMaybe }
                , Cmd.none
                , NoOutMsg
                )

        HandlePressed clientY ->
            ( { model | drag = Just { startY = clientY, startHeight = model.fieldHeight } }, Cmd.none, NoOutMsg )

        HandleDragged clientY ->
            case model.drag of
                Just drag ->
                    ( { model | fieldHeight = clamp minFieldHeight maxFieldHeight (drag.startHeight + (clientY - drag.startY)) }
                    , Cmd.none
                    , NoOutMsg
                    )

                Nothing ->
                    ( model, Cmd.none, NoOutMsg )

        HandleReleased ->
            ( { model | drag = Nothing }, Cmd.none, NoOutMsg )

        Scrolled scrollTop ->
            ( { model | scrollTop = scrollTop }, Cmd.none, NoOutMsg )


committed : Int -> Int -> (Int -> OpKind) -> OutMsg
committed was now setting =
    if now == was then
        NoOutMsg

    else
        Record (always (setting now))


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Port.typstHighlighted GotHighlightTree
        , case model.drag of
            Just _ ->
                Sub.batch
                    [ Browser.Events.onMouseMove (Decode.map HandleDragged (Decode.field "clientY" Decode.float))
                    , Browser.Events.onMouseUp (Decode.succeed HandleReleased)
                    ]

            Nothing ->
                Sub.none
        ]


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
                    [ div
                        [ class "note-editor-field-wrap"
                        , style "height" (String.fromFloat model.fieldHeight ++ "px")
                        ]
                        [ div [ class "note-editor-highlight" ]
                            [ div
                                [ class "note-editor-highlight-scroll"
                                , style "transform" ("translateY(-" ++ String.fromFloat model.scrollTop ++ "px)")
                                ]
                                [ case model.highlightTree of
                                    Just tree ->
                                        Highlight.view tree

                                    Nothing ->
                                        text model.preambleDraft
                                ]
                            ]
                        , textarea
                            [ id preambleFieldId
                            , class "note-editor-field"
                            , placeholder "Typst preamble"
                            , value model.preambleDraft
                            , attribute "autocorrect" "off"
                            , attribute "autocapitalize" "off"
                            , spellcheck False
                            , onInput PreambleChanged
                            , on "scroll" (Decode.map Scrolled (Decode.at [ "target", "scrollTop" ] Decode.float))
                            , Keymap.onKeyDown False KeyOutcome
                            ]
                            []
                        , div
                            [ class "note-editor-resize-handle"
                            , preventDefaultOn "mousedown"
                                (Decode.map (\clientY -> ( HandlePressed clientY, True )) (Decode.field "clientY" Decode.float))
                            ]
                            []
                        ]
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
