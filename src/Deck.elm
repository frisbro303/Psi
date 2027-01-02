module Deck exposing (Deck, applyOp, emptyDeck, fromOpsLog, isIntroduced, learningLater, newCardsToday, nextDue, ratingsByDay, toList)

import Date
import Deck.Card as Card
import Deck.FSRS as FSRS
import Deck.Learning as Learning
import Dict exposing (Dict)
import Ops.Op exposing (Op, OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Set exposing (Set)
import Time exposing (Posix)
import UUID


type Deck
    = Deck
        { cards : Dict String Card.Card
        , introduced : Set String
        , firstReviews : Dict String Posix
        , ratingsByDay : Dict Int (List FSRS.Rating)
        }


emptyDeck : Deck
emptyDeck =
    Deck { cards = Dict.empty, introduced = Set.empty, firstReviews = Dict.empty, ratingsByDay = Dict.empty }


toList : Deck -> List Card.Card
toList (Deck { cards }) =
    Dict.values cards


nextDue : Time.Zone -> Int -> Posix -> Deck -> Maybe Card.Card
nextDue zone dailyNewLimit now deck =
    let
        allowNewIntroductions =
            newCardsToday zone now deck < dailyNewLimit

        shown =
            toList deck
                |> List.filter (\card -> Card.isDue now card && (allowNewIntroductions || isIntroduced deck card))

        earliest =
            List.sortBy (\card -> Time.posixToMillis card.fsrs.due) >> List.head
    in
    case earliest (List.filter Card.isLearning shown) of
        Just card ->
            Just card

        Nothing ->
            case earliest shown of
                Just card ->
                    Just card

                Nothing ->
                    learningLater now deck
                        |> Maybe.andThen
                            (\card ->
                                if Time.posixToMillis card.fsrs.due <= Time.posixToMillis now + Learning.learnAhead then
                                    Just card

                                else
                                    Nothing
                            )


learningLater : Posix -> Deck -> Maybe Card.Card
learningLater now deck =
    toList deck
        |> List.filter (\card -> Card.isLearning card && not (Card.isDue now card))
        |> List.sortBy (\card -> Time.posixToMillis card.fsrs.due)
        |> List.head


isIntroduced : Deck -> Card.Card -> Bool
isIntroduced (Deck deck) card =
    Set.member (UUID.toString card.id) deck.introduced


ratingsByDay : Deck -> Dict Int (List FSRS.Rating)
ratingsByDay (Deck deck) =
    deck.ratingsByDay


newCardsToday : Time.Zone -> Posix -> Deck -> Int
newCardsToday zone now (Deck deck) =
    let
        today =
            FSRS.dateOf zone now
    in
    deck.firstReviews
        |> Dict.values
        |> List.filter (\t -> FSRS.dateOf zone t == today)
        |> List.length


recordReview : Time.Zone -> Posix -> Card.CardId -> FSRS.Rating -> Deck -> Deck
recordReview zone at id rating (Deck deck) =
    let
        key =
            UUID.toString id

        day =
            Date.toRataDie (FSRS.dateOf zone at)
    in
    Deck
        { deck
            | introduced = Set.insert key deck.introduced
            , firstReviews =
                if Dict.member key deck.firstReviews then
                    deck.firstReviews

                else
                    Dict.insert key at deck.firstReviews
            , ratingsByDay = Dict.update day (Maybe.withDefault [] >> (::) rating >> Just) deck.ratingsByDay
        }


getCard : Card.CardId -> Deck -> Maybe Card.Card
getCard id (Deck { cards }) =
    Dict.get (UUID.toString id) cards


insertCard : Card.Card -> Deck -> Deck
insertCard card (Deck deck) =
    Deck { deck | cards = Dict.insert (UUID.toString card.id) card deck.cards }


removeCard : Card.CardId -> Deck -> Deck
removeCard id (Deck deck) =
    Deck { deck | cards = Dict.remove (UUID.toString id) deck.cards }


updateCard : Card.CardId -> (Card.Card -> Card.Card) -> Deck -> Deck
updateCard id transform deck =
    case getCard id deck of
        Nothing ->
            deck

        Just card ->
            insertCard (transform card) deck


applyOp : Time.Zone -> Float -> Op -> Deck -> Deck
applyOp zone desiredRetention op deck =
    case op.opKind of
        CreateCard { id, front, back, source } ->
            insertCard
                (Card.new id front back op.timeStamp |> (\card -> { card | source = source }))
                deck

        EditCard { id, front, back, source } ->
            updateCard id
                (\card -> { card | front = front, back = back, source = Maybe.withDefault card.source (Maybe.map Just source) })
                deck

        DeleteCard id ->
            removeCard id deck

        ReviewCard { id, rating } ->
            updateCard id
                (Card.review zone desiredRetention op.timeStamp rating)
                (recordReview zone op.timeStamp id rating deck)

        ResetToLearning id ->
            updateCard id
                (Card.resetToLearning op.timeStamp)
                deck

        DeferCard { id, days } ->
            updateCard id
                (Card.defer days op.timeStamp)
                deck

        PlaceCard { id, at } ->
            updateCard id (Card.place at) deck

        SetPreamble _ ->
            deck

        SetRetention _ ->
            deck

        SetDailyNewLimit _ ->
            deck

        SetDeferDays _ ->
            deck

        AddImage _ ->
            deck


fromOpsLog : Time.Zone -> Float -> OpsLog -> Deck
fromOpsLog zone desiredRetention opsLog =
    OpsLog.foldl (applyOp zone desiredRetention) emptyDeck opsLog
