module Deck.CardTest exposing (suite)

import Deck.Card as Card
import Deck.FSRS exposing (Rating(..))
import Deck.Learning exposing (minute)
import Expect
import Random
import Test exposing (Test, describe, test)
import Time
import UUID exposing (UUID)


cardId : UUID
cardId =
    Random.step UUID.generator (Random.initialSeed 1) |> Tuple.first


now : Time.Posix
now =
    Time.millisToPosix 1000000


suite : Test
suite =
    describe "Deck.Card"
        [ test "a freshly created card is due immediately" <|
            \_ ->
                Card.new cardId "front" "back" now
                    |> Card.isDue now
                    |> Expect.equal True
        , test "deferring pushes the due date into the future, out of range for `now`" <|
            \_ ->
                Card.new cardId "front" "back" now
                    |> Card.defer 2 now
                    |> Card.isDue now
                    |> Expect.equal False
        , test "resetToLearning clears prior review progress back to a fresh card's state" <|
            \_ ->
                let
                    reviewed =
                        Card.new cardId "front" "back" now
                            |> Card.review Time.utc 0.9 now Good

                    reset =
                        Card.resetToLearning now reviewed
                in
                Expect.all
                    [ \c -> c.fsrs.stability |> Expect.equal 0
                    , \c -> c.fsrs.difficulty |> Expect.equal 0
                    , \c -> Card.isDue now c |> Expect.equal True
                    ]
                    reset
        , test "front/back text survives a review" <|
            \_ ->
                Card.new cardId "front" "back" now
                    |> Card.review Time.utc 0.9 now Good
                    |> (\c -> ( c.front, c.back ))
                    |> Expect.equal ( "front", "back" )
        , test "a new card goes through the learning steps before it waits a day" <|
            \_ ->
                let
                    fresh =
                        Card.new cardId "front" "back" start

                    first =
                        answered start Good fresh
                in
                Expect.all
                    [ \_ -> answered start Again fresh |> dueIn start |> Expect.equal minute
                    , \_ -> answered start Hard fresh |> dueIn start |> Expect.equal (11 * minute // 2)
                    , \_ -> first |> dueIn start |> Expect.equal (10 * minute)
                    , \_ -> Card.isLearning first |> Expect.equal True
                    , \_ -> answered (later first) Hard first |> dueIn (later first) |> Expect.equal (10 * minute)
                    , \_ -> answered (later first) Again first |> dueIn (later first) |> Expect.equal minute
                    , \_ -> answered (later first) Good first |> Card.isLearning |> Expect.equal False
                    , \_ -> answered (later first) Good first |> dueIn (later first) |> Expect.atLeast day
                    ]
                    ()
        , test "easy skips the steps and waits longer than good would" <|
            \_ ->
                let
                    fresh =
                        Card.new cardId "front" "back" start

                    easy =
                        answered start Easy fresh

                    good =
                        fresh |> answered start Good |> answered start Good
                in
                Expect.all
                    [ \_ -> Card.isLearning easy |> Expect.equal False
                    , \_ -> dueIn start easy |> Expect.greaterThan (dueIn start good)
                    ]
                    ()
        , test "a lapse sends a graduated card to relearning for ten minutes" <|
            \_ ->
                let
                    graduated =
                        Card.new cardId "front" "back" start |> answered start Good |> answered start Good

                    forgot =
                        answered (later graduated) Again graduated
                in
                Expect.all
                    [ \_ -> Card.isLearning forgot |> Expect.equal True
                    , \_ -> dueIn (later graduated) forgot |> Expect.equal (10 * minute)
                    , \_ -> answered (later forgot) Good forgot |> Card.isLearning |> Expect.equal False
                    ]
                    ()
        , test "forgetting during the steps lowers the memory" <|
            \_ ->
                let
                    fresh =
                        Card.new cardId "front" "back" start

                    first =
                        answered start Good fresh
                in
                answered (later first) Again first
                    |> .fsrs
                    |> .stability
                    |> Expect.lessThan first.fsrs.stability
        ]


start : Time.Posix
start =
    Time.millisToPosix (1000 * day + 12 * 60 * minute)


day : Int
day =
    86400000


answered : Time.Posix -> Rating -> Card.Card -> Card.Card
answered at rating card =
    Card.review Time.utc 0.9 at rating card


dueIn : Time.Posix -> Card.Card -> Int
dueIn from card =
    Time.posixToMillis card.fsrs.due - Time.posixToMillis from


later : Card.Card -> Time.Posix
later card =
    card.fsrs.due
