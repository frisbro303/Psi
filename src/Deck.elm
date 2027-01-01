module Deck exposing (Deck, applyOp, emptyDeck, fromOpsLog, getCard, introducedCardIds, isIntroduced, learningLater, newCardsToday, nextDue, toList)

import Deck.Card as Card
import Deck.FSRS as FSRS
import Deck.Learning as Learning
import Dict exposing (Dict)
import Ops.Op exposing (Op, OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Set
import Time exposing (Posix)
import UUID


type Deck
    = Deck { cards : Dict String Card.Card }


emptyDeck : Deck
emptyDeck =
    Deck { cards = Dict.empty }


toList : Deck -> List Card.Card
toList (Deck { cards }) =
    Dict.values cards


nextDue : Time.Zone -> Int -> Posix -> OpsLog -> Deck -> Maybe Card.Card
nextDue zone dailyNewLimit now opsLog deck =
    let
        allowNewIntroductions =
            newCardsToday zone now opsLog < dailyNewLimit

        introduced =
            introducedCardIds opsLog

        shown =
            toList deck
                |> List.filter (\card -> Card.isDue now card && (allowNewIntroductions || isIntroduced introduced card))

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


introducedCardIds : OpsLog -> Set.Set String
introducedCardIds opsLog =
    OpsLog.foldl
        (\op acc ->
            case op.opKind of
                ReviewCard { id } ->
                    Set.insert (UUID.toString id) acc

                _ ->
                    acc
        )
        Set.empty
        opsLog


isIntroduced : Set.Set String -> Card.Card -> Bool
isIntroduced introduced card =
    Set.member (UUID.toString card.id) introduced


newCardsToday : Time.Zone -> Posix -> OpsLog -> Int
newCardsToday zone now opsLog =
    let
        today =
            FSRS.dateOf zone now

        firstReviewByCard =
            OpsLog.foldl
                (\op acc ->
                    case op.opKind of
                        ReviewCard { id } ->
                            if Dict.member (UUID.toString id) acc then
                                acc

                            else
                                Dict.insert (UUID.toString id) op.timeStamp acc

                        _ ->
                            acc
                )
                Dict.empty
                opsLog
    in
    firstReviewByCard
        |> Dict.values
        |> List.filter (\t -> FSRS.dateOf zone t == today)
        |> List.length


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
                deck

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
