module Deck.Card exposing (Card, CardId, Source, defer, isDue, isLearning, new, place, resetToLearning, review, sourceLabel)

import Deck.FSRS as FSRS exposing (Rating(..))
import Deck.Learning as Learning exposing (Steps)
import Time exposing (Posix)
import UUID exposing (UUID)


type alias CardId =
    UUID


type alias Card =
    { id : CardId
    , front : String
    , back : String
    , fsrs : FSRS.State
    , steps : Maybe Steps
    , source : Maybe Source
    }


type alias Source =
    { path : String
    , hash : String
    , page : Int
    , quote : String
    }


new : CardId -> String -> String -> Posix -> Card
new id front back now =
    { id = id
    , front = front
    , back = back
    , fsrs = FSRS.initialState now
    , steps = Nothing
    , source = Nothing
    }


isLearning : Card -> Bool
isLearning card =
    card.steps /= Nothing


review : Time.Zone -> Float -> Posix -> Rating -> Card -> Card
review zone desiredRetention now rating card =
    let
        isNew =
            FSRS.isNew card.fsrs

        was =
            if isNew then
                Nothing

            else
                Just ( card.fsrs.stability, card.fsrs.difficulty )

        elapsed =
            toFloat (FSRS.elapsedDays zone card.fsrs.lastReview now)

        ( stability, difficulty ) =
            FSRS.memory was elapsed rating

        after delay nextSteps =
            { card
                | fsrs = { due = later delay now, stability = stability, difficulty = difficulty, lastReview = now }
                , steps = nextSteps
            }

        days s =
            FSRS.intervalDays desiredRetention s

        graduated d =
            after (round (d * 86400000)) Nothing

        steps =
            case ( card.steps, isNew ) of
                ( Just current, _ ) ->
                    Just current

                ( Nothing, True ) ->
                    Just (Learning.first False)

                ( Nothing, False ) ->
                    Nothing
    in
    case ( steps, rating ) of
        ( Nothing, Again ) ->
            case Learning.again True of
                Just ( delay, relearning ) ->
                    after delay (Just relearning)

                Nothing ->
                    graduated (days stability)

        ( Nothing, _ ) ->
            graduated (days stability)

        ( Just current, Again ) ->
            case Learning.again current.relearning of
                Just ( delay, restarted ) ->
                    after delay (Just restarted)

                Nothing ->
                    graduated (days stability)

        ( Just current, Hard ) ->
            case Learning.hard current of
                Just delay ->
                    after delay (Just current)

                Nothing ->
                    graduated (days stability)

        ( Just current, Good ) ->
            case Learning.good current of
                Just ( delay, next ) ->
                    after delay (Just next)

                Nothing ->
                    graduated (days stability)

        ( Just _, Easy ) ->
            let
                ( goodStability, _ ) =
                    FSRS.memory was elapsed Good
            in
            graduated (max (days stability) (toFloat (round (days goodStability)) + 1))


resetToLearning : Posix -> Card -> Card
resetToLearning now card =
    { card | fsrs = FSRS.initialState now, steps = Nothing }


defer : Int -> Posix -> Card -> Card
defer days now card =
    let
        fsrs =
            card.fsrs
    in
    { card | fsrs = { fsrs | due = later (days * 86400000) now } }


place : Posix -> Card -> Card
place at card =
    let
        fsrs =
            card.fsrs
    in
    if FSRS.isNew fsrs && card.steps == Nothing then
        { card | fsrs = { fsrs | due = at } }

    else
        card


later : Int -> Posix -> Posix
later millis t =
    Time.millisToPosix (Time.posixToMillis t + millis)


isDue : Posix -> Card -> Bool
isDue now card =
    Time.posixToMillis card.fsrs.due
        <= Time.posixToMillis now


sourceLabel : Source -> String
sourceLabel source =
    let
        name =
            source.path |> String.split "/" |> List.reverse |> List.head |> Maybe.withDefault source.path

        paper =
            if String.endsWith ".pdf" name then
                String.dropRight 4 name

            else
                name
    in
    paper ++ ", p. " ++ String.fromInt source.page
