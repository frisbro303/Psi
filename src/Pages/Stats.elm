module Pages.Stats exposing (Model, Msg, init, requestSummary, update, view)

import Context exposing (Context)
import Deck
import Deck.Settings as Settings
import Html exposing (Html, div, h3, option, p, select, text)
import Html.Attributes exposing (class, selected, value)
import Html.Events exposing (onInput)
import Pages.Stats.Charts as Charts
import Pages.Stats.Data as Data exposing (Forecast, History, Projection, Recall, Summary)
import Task
import Time


type Model
    = Loading
    | Loaded LoadedState


type alias LoadedState =
    { summary : Summary
    , historyDays : Int
    , history : History
    , forecastDays : Int
    , forecast : Forecast
    , projectionDays : Int
    , projection : Projection
    , recallDays : Int
    , recall : Recall
    }


defaultHistoryDays : Int
defaultHistoryDays =
    30


defaultRecallDays : Int
defaultRecallDays =
    90


defaultProjectionDays : Int
defaultProjectionDays =
    90


defaultForecastDays : Int
defaultForecastDays =
    30


init : ( Model, Cmd Msg )
init =
    ( Loading, requestSummary )


requestSummary : Cmd Msg
requestSummary =
    Task.perform GotTimeForSummary Time.now


type Msg
    = GotTimeForSummary Time.Posix
    | HistoryDaysChanged Int
    | GotTimeForHistory Int Time.Posix
    | ForecastDaysChanged Int
    | RecallDaysChanged Int
    | GotTimeForRecall Int Time.Posix
    | GotTimeForForecast Int Time.Posix
    | ProjectionDaysChanged Int
    | GotTimeForProjection Int Time.Posix


update : Context -> Msg -> Model -> ( Model, Cmd Msg )
update context msg model =
    let
        opsLog =
            context.log

        deck () =
            Deck.fromOpsLog context.zone (Settings.desiredRetention context.settings) opsLog

        projectionFor days now =
            Data.projection context.zone (Settings.desiredRetention context.settings) context.settings.dailyNewLimit days now opsLog (deck ())

        recallFor days now =
            Data.recall context.zone (Settings.desiredRetention context.settings) context.settings.dailyNewLimit days now opsLog (deck ())
    in
    case msg of
        GotTimeForSummary now ->
            ( Loaded
                { summary = Data.summarize context.zone context.settings.dailyNewLimit now opsLog (deck ())
                , historyDays = defaultHistoryDays
                , history = Data.history context.zone now defaultHistoryDays opsLog
                , forecastDays = defaultForecastDays
                , forecast = Data.forecast context.zone defaultForecastDays now opsLog (deck ())
                , projectionDays = defaultProjectionDays
                , projection = projectionFor defaultProjectionDays now
                , recallDays = defaultRecallDays
                , recall = recallFor defaultRecallDays now
                }
            , Cmd.none
            )

        HistoryDaysChanged days ->
            ( model, Task.perform (GotTimeForHistory days) Time.now )

        GotTimeForHistory days now ->
            case model of
                Loaded state ->
                    ( Loaded { state | historyDays = days, history = Data.history context.zone now days opsLog }, Cmd.none )

                Loading ->
                    ( model, Cmd.none )

        RecallDaysChanged days ->
            ( model, Task.perform (GotTimeForRecall days) Time.now )

        GotTimeForRecall days now ->
            case model of
                Loaded state ->
                    ( Loaded { state | recallDays = days, recall = recallFor days now }, Cmd.none )

                Loading ->
                    ( model, Cmd.none )

        ProjectionDaysChanged days ->
            ( model, Task.perform (GotTimeForProjection days) Time.now )

        GotTimeForProjection days now ->
            case model of
                Loaded state ->
                    ( Loaded { state | projectionDays = days, projection = projectionFor days now }, Cmd.none )

                Loading ->
                    ( model, Cmd.none )

        ForecastDaysChanged days ->
            ( model, Task.perform (GotTimeForForecast days) Time.now )

        GotTimeForForecast days now ->
            case model of
                Loaded state ->
                    ( Loaded { state | forecastDays = days, forecast = Data.forecast context.zone days now opsLog (deck ()) }, Cmd.none )

                Loading ->
                    ( model, Cmd.none )


view : Model -> Html Msg
view model =
    case model of
        Loading ->
            p [ class "stats-loading" ] [ text "Loading..." ]

        Loaded state ->
            let
                totals =
                    Data.retentionTotals state.history
            in
            div []
                [ h3 [ class "history-heading" ] [ text "General" ]
                , div [ class "stats-grid" ]
                    [ statTile (String.fromInt state.summary.total) "Total cards"
                    , statTile (String.fromInt state.summary.due) "Due now"
                    , statTile (String.fromInt state.summary.learning) "Learning"
                    , statTile (String.fromInt state.summary.new) "New"
                    , statTile (dailyStreakLabel state.summary.dailyStreak) "Daily streak"
                    , statTile (retainedLabel state.summary.retainedPercent) "Retained now"
                    ]
                , div [ class "history-heading-row" ]
                    [ h3 [ class "history-heading" ] [ text "Reviews" ]
                    , daysSelect "Last" HistoryDaysChanged state.historyDays
                    ]
                , div [ class "history-card" ]
                    [ Charts.viewHistoryChart state.history
                    , Charts.viewHistoryLegend
                    ]
                , div [ class "history-heading-row" ]
                    [ h3 [ class "history-heading" ] [ text "Forecast" ]
                    , daysSelect "Next" ForecastDaysChanged state.forecastDays
                    ]
                , div [ class "history-card" ]
                    [ Charts.viewForecastChart state.forecast ]
                , div [ class "history-heading-row" ]
                    [ h3 [ class "history-heading" ] [ text "Workload projection" ]
                    , daysSelect "Next" ProjectionDaysChanged state.projectionDays
                    ]
                , div [ class "history-card" ]
                    [ Charts.viewProjectionChart state.projection
                    , Charts.viewProjectionLegend
                    ]
                , div [ class "history-heading-row" ]
                    [ h3 [ class "history-heading" ] [ text "Recall" ]
                    , daysSelect "Next" RecallDaysChanged state.recallDays
                    ]
                , div [ class "history-card" ]
                    [ Charts.viewRecallChart state.recall ]
                , h3 [ class "history-heading retention-heading" ] [ text "Retention" ]
                , div [ class "history-card" ]
                    [ div [ class "retention-row" ]
                        [ div [ class "retention-chart-wrap" ] [ Charts.viewRetentionDonut totals ]
                        , Charts.viewRetentionLegend totals
                        ]
                    ]
                ]


dailyStreakLabel : Int -> String
dailyStreakLabel streak =
    String.fromInt streak
        ++ (if streak == 1 then
                " day"

            else
                " days"
           )


retainedLabel : Maybe Int -> String
retainedLabel maybePercent =
    case maybePercent of
        Just percent ->
            String.fromInt percent ++ "%"

        Nothing ->
            "—"


statTile : String -> String -> Html msg
statTile val label =
    div [ class "stat-tile" ]
        [ div [ class "stat-value" ] [ text val ]
        , div [ class "stat-label" ] [ text label ]
        ]


daysSelect : String -> (Int -> Msg) -> Int -> Html Msg
daysSelect direction toMsg selectedDays =
    select
        [ class "link-select"
        , onInput (String.toInt >> Maybe.withDefault selectedDays >> toMsg)
        ]
        (List.map
            (\days ->
                option [ value (String.fromInt days), selected (days == selectedDays) ]
                    [ text
                        (direction
                            ++ (if days == 365 then
                                    " year"

                                else
                                    " " ++ String.fromInt days ++ " days"
                               )
                        )
                    ]
            )
            [ 7, 30, 90, 365 ]
        )
