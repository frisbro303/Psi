module Pages.Review exposing (Model, Msg, OutMsg(..), editBack, editFront, init, isIdle, isRevealed, preambleChanged, rate, requestPick, reveal, subscriptions, themeChanged, update, view, viewActions)

import Cat
import Context exposing (Context)
import Deck
import Deck.Card as Card
import Deck.FSRS exposing (Rating(..))
import Deck.Settings as Settings
import Html exposing (Html, button, div, hr, p, span, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Ops.Op exposing (Change, OpKind(..))
import Task
import Time
import Typst.Editor as Editor


type Model
    = NotAsked
    | Empty (Maybe Int)
    | Reviewing CurrentCard


type alias CurrentCard =
    { id : Card.CardId
    , front : Editor.Model
    , back : Editor.Model
    , revealed : Bool
    , menuOpen : Bool
    , source : Maybe Card.Source
    }


init : Model
init =
    NotAsked


isIdle : Model -> Bool
isIdle model =
    case model of
        Reviewing _ ->
            False

        _ ->
            True


isRevealed : Model -> Bool
isRevealed model =
    case model of
        Reviewing current ->
            current.revealed

        _ ->
            False


reveal : Msg
reveal =
    RevealClicked


editFront : Msg
editFront =
    FrontMsg Editor.requestFocus


editBack : Msg
editBack =
    BackMsg Editor.requestFocus


themeChanged : Msg
themeChanged =
    ThemeChanged


preambleChanged : String -> Msg
preambleChanged =
    PreambleChanged


rate : Rating -> Msg
rate =
    RateClicked


requestPick : Cmd Msg
requestPick =
    Task.perform GotTimeForPick Time.now


type Msg
    = GotTimeForPick Time.Posix
    | FrontMsg Editor.Msg
    | BackMsg Editor.Msg
    | RevealClicked
    | RateClicked Rating
    | MenuToggled
    | DeleteClicked
    | ResetLearningClicked
    | DeferClicked
    | SplitClicked
    | AddCardClicked
    | LoginClicked
    | ThemeChanged
    | PreambleChanged String


type OutMsg
    = NoOutMsg
    | Record Change
    | AddRequested
    | LoginRequested
    | SplitRequested { id : Card.CardId, front : String, back : String, source : Maybe Card.Source }


update : Context -> Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update context msg model =
    case msg of
        GotTimeForPick now ->
            let
                deck =
                    Deck.fromOpsLog context.zone (Settings.desiredRetention context.settings) context.log
            in
            case Deck.nextDue context.zone context.settings.dailyNewLimit now context.log deck of
                Nothing ->
                    ( Empty
                        (Deck.learningLater now deck
                            |> Maybe.map (\card -> Time.posixToMillis card.fsrs.due - Time.posixToMillis now)
                        )
                    , Cmd.none
                    , NoOutMsg
                    )

                Just card ->
                    let
                        ( frontModel, frontCmd ) =
                            Editor.initWithSource "review-front" "Front" "i" False context.preamble context.images card.front

                        ( backModel, backCmd ) =
                            Editor.initWithSource "review-back" "Back" "o" False context.preamble context.images card.back
                    in
                    ( Reviewing
                        { id = card.id
                        , front = frontModel
                        , back = backModel
                        , revealed = False
                        , menuOpen = False
                        , source = card.source
                        }
                    , Cmd.batch [ Cmd.map FrontMsg frontCmd, Cmd.map BackMsg backCmd ]
                    , NoOutMsg
                    )

        FrontMsg frontMsg ->
            case model of
                Reviewing current ->
                    let
                        ( frontModel, cmd, outMsg ) =
                            Editor.update frontMsg current.front

                        edited =
                            { current | front = frontModel }
                    in
                    ( Reviewing edited
                    , Cmd.map FrontMsg cmd
                    , editorOut True edited outMsg
                    )

                _ ->
                    ( model, Cmd.none, NoOutMsg )

        BackMsg backMsg ->
            case model of
                Reviewing current ->
                    let
                        ( backModel, cmd, outMsg ) =
                            Editor.update backMsg current.back

                        edited =
                            { current | back = backModel }
                    in
                    ( Reviewing edited
                    , Cmd.map BackMsg cmd
                    , editorOut False edited outMsg
                    )

                _ ->
                    ( model, Cmd.none, NoOutMsg )

        RevealClicked ->
            case model of
                Reviewing current ->
                    ( Reviewing { current | revealed = True }, Cmd.none, NoOutMsg )

                _ ->
                    ( model, Cmd.none, NoOutMsg )

        RateClicked rating ->
            onCurrent (\current -> always (ReviewCard { id = current.id, rating = rating })) model

        MenuToggled ->
            case model of
                Reviewing current ->
                    ( Reviewing { current | menuOpen = not current.menuOpen }, Cmd.none, NoOutMsg )

                _ ->
                    ( model, Cmd.none, NoOutMsg )

        DeleteClicked ->
            onCurrent (\current -> always (DeleteCard current.id)) model

        ResetLearningClicked ->
            onCurrent (\current -> always (ResetToLearning current.id)) model

        DeferClicked ->
            onCurrent (\current -> always (DeferCard { id = current.id, days = context.settings.deferDays })) model

        SplitClicked ->
            case model of
                Reviewing current ->
                    ( NotAsked
                    , Cmd.none
                    , SplitRequested
                        { id = current.id
                        , front = Editor.currentSource current.front
                        , back = Editor.currentSource current.back
                        , source = current.source
                        }
                    )

                _ ->
                    ( model, Cmd.none, NoOutMsg )

        AddCardClicked ->
            ( model, Cmd.none, AddRequested )

        LoginClicked ->
            ( model, Cmd.none, LoginRequested )

        ThemeChanged ->
            updateBothEditors Editor.recompile model

        PreambleChanged newPreamble ->
            updateBothEditors (Editor.preambleChanged newPreamble) model


onCurrent : (CurrentCard -> Change) -> Model -> ( Model, Cmd Msg, OutMsg )
onCurrent change model =
    case model of
        Reviewing current ->
            ( NotAsked, Cmd.none, Record (change current) )

        _ ->
            ( model, Cmd.none, NoOutMsg )


editorOut : Bool -> CurrentCard -> Editor.OutMsg -> OutMsg
editorOut isFront current outMsg =
    case outMsg of
        Editor.SourceCommitted newSource ->
            let
                ( front, back ) =
                    if isFront then
                        ( newSource, Editor.currentSource current.back )

                    else
                        ( Editor.currentSource current.front, newSource )
            in
            Record (always (EditCard { id = current.id, front = front, back = back, source = Nothing }))

        Editor.ImageAdded imgId data ->
            Record (always (AddImage { id = imgId, data = data }))

        Editor.NoOutMsg ->
            NoOutMsg

        Editor.ShiftEnterChain ->
            NoOutMsg


updateBothEditors : Editor.Msg -> Model -> ( Model, Cmd Msg, OutMsg )
updateBothEditors editorMsg model =
    case model of
        Reviewing current ->
            let
                ( frontModel, frontCmd, _ ) =
                    Editor.update editorMsg current.front

                ( backModel, backCmd, _ ) =
                    Editor.update editorMsg current.back
            in
            ( Reviewing { current | front = frontModel, back = backModel }
            , Cmd.batch [ Cmd.map FrontMsg frontCmd, Cmd.map BackMsg backCmd ]
            , NoOutMsg
            )

        _ ->
            ( model, Cmd.none, NoOutMsg )


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Reviewing current ->
            Sub.batch
                [ Sub.map FrontMsg (Editor.subscriptions current.front)
                , Sub.map BackMsg (Editor.subscriptions current.back)
                ]

        Empty (Just _) ->
            Time.every 15000 GotTimeForPick

        _ ->
            Sub.none


view : Int -> Bool -> Model -> Html Msg
view deferDays isLoggedIn model =
    case model of
        NotAsked ->
            p [ class "review-empty" ] [ text "Loading..." ]

        Empty learningIn ->
            div [ class "review-empty-state" ]
                ([ Cat.view
                 , p [ class "review-empty" ] [ text "No cards due." ]
                 , p [ class "review-empty review-empty-subtitle" ]
                    [ text
                        (case learningIn of
                            Just millis ->
                                "A card you're learning comes back in " ++ duration millis ++ "."

                            Nothing ->
                                "Great work, you're all caught up."
                        )
                    ]
                 , button [ class "button-primary", onClick AddCardClicked ] [ text "Add a card now" ]
                 ]
                    ++ (if isLoggedIn then
                            []

                        else
                            [ button [ class "button-ghost", onClick LoginClicked ] [ text "Log in to sync" ] ]
                       )
                )

        Reviewing current ->
            div [ class "review-stage" ]
                [ div [ class "card-menu" ]
                    (button [ class "page-icon", onClick MenuToggled ]
                        [ text "⋯" ]
                        :: (if current.menuOpen then
                                [ div [ class "context-menu-overlay", onClick MenuToggled ] []
                                , div [ class "card-menu-popover" ]
                                    [ button
                                        [ class "context-menu-item"
                                        , onClick ResetLearningClicked
                                        ]
                                        [ text "Push to learning" ]
                                    , button
                                        [ class "context-menu-item"
                                        , onClick SplitClicked
                                        ]
                                        [ text "Split" ]
                                    , button
                                        [ class "context-menu-item"
                                        , onClick DeferClicked
                                        ]
                                        [ text ("Defer (+" ++ String.fromInt deferDays ++ " days)") ]
                                    , button
                                        [ class "context-menu-item context-menu-item--danger"
                                        , onClick DeleteClicked
                                        ]
                                        [ text "Delete" ]
                                    ]
                                ]

                            else
                                []
                           )
                    )
                , div [ class "review-card-area" ]
                    (Html.map FrontMsg (Editor.view current.front)
                        :: (if current.revealed then
                                [ hr [ class "review-divider" ] []
                                , Html.map BackMsg (Editor.view current.back)
                                ]

                            else
                                []
                           )
                        ++ (case current.source of
                                Just source ->
                                    [ p [ class "review-source" ] [ text (Card.sourceLabel source) ] ]

                                Nothing ->
                                    []
                           )
                    )
                ]


viewActions : Model -> Html Msg
viewActions model =
    case model of
        Reviewing current ->
            div [ class "review-fixed-content" ]
                [ div [ class "review-actions" ]
                    (if current.revealed then
                        [ div [ class "grade-buttons" ]
                            [ ratingButton "review-rating--again" (RateClicked Again) "Again" "1"
                            , ratingButton "review-rating--hard" (RateClicked Hard) "Hard" "2"
                            , ratingButton "review-rating--good" (RateClicked Good) "Good" "3"
                            , ratingButton "review-rating--easy" (RateClicked Easy) "Easy" "4"
                            ]
                        ]

                     else
                        [ button [ class "review-reveal", onClick RevealClicked ]
                            [ text "Show answer", span [ class "btn-hint" ] [ text "Space" ] ]
                        ]
                    )
                ]

        _ ->
            text ""


ratingButton : String -> Msg -> String -> String -> Html Msg
ratingButton modifierClass msg label hint =
    button [ class ("review-rating " ++ modifierClass), onClick msg ]
        [ text label, span [ class "btn-hint" ] [ text hint ] ]


duration : Int -> String
duration millis =
    let
        minutes =
            max 1 (ceiling (toFloat millis / 60000))

        ( days, hours, mins ) =
            ( minutes // 1440, modBy 1440 minutes // 60, modBy 60 minutes )

        unit n name =
            String.fromInt n
                ++ " "
                ++ name
                ++ (if n == 1 || name == "h" || name == "min" then
                        ""

                    else
                        "s"
                   )
    in
    if days > 0 then
        unit days "day"
            ++ (if hours > 0 then
                    " " ++ unit hours "h"

                else
                    ""
               )

    else if hours > 0 then
        unit hours "h"
            ++ (if mins > 0 then
                    " " ++ unit mins "min"

                else
                    ""
               )

    else
        unit mins "min"
