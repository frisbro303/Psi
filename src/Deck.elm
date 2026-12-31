module Deck exposing (Deck, fromOpsLog, introducedCardIds, isIntroduced, newCardsToday, nextDue, toList)

import Dict exposing (Dict)
import Ops.Op exposing (Op, OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Deck.Card as Card
import Deck.FSRS as FSRS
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


getDue : Posix -> Deck -> List Card.Card
getDue now (Deck { cards }) =
    cards
        |> Dict.values
        |> List.filter (Card.isDue now)


nextDue : Int -> Posix -> OpsLog -> Deck -> Maybe Card.Card
nextDue dailyNewLimit now opsLog deck =
    let
        allowNewIntroductions =
            newCardsToday now opsLog < dailyNewLimit

        introduced =
            introducedCardIds opsLog
    in
    getDue now deck
        |> List.filter (\card -> allowNewIntroductions || isIntroduced introduced card)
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


newCardsToday : Posix -> OpsLog -> Int
newCardsToday now opsLog =
    let
        today =
            FSRS.dateOf now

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
        |> List.filter (\t -> FSRS.dateOf t == today)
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


applyOp : Float -> Op -> Deck -> Deck
applyOp desiredRetention op deck =
    case op.opKind of
        CreateCard { id, front, back } ->
            insertCard
                (Card.new id front back op.timeStamp)
                deck

        EditCard { id, front, back } ->
            updateCard id
                (\card -> { card | front = front, back = back })
                deck

        DeleteCard id ->
            removeCard id deck

        ReviewCard { id, rating } ->
            updateCard id
                (Card.review desiredRetention op.timeStamp rating)
                deck

        ResetToLearning id ->
            updateCard id
                (Card.resetToLearning op.timeStamp)
                deck

        DeferCard { id, days } ->
            updateCard id
                (Card.defer days op.timeStamp)
                deck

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


fromOpsLog : Float -> OpsLog -> Deck
fromOpsLog desiredRetention opsLog =
    OpsLog.foldl (applyOp desiredRetention) emptyDeck opsLog
