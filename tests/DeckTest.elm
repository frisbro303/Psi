module DeckTest exposing (suite)

import Deck
import Deck.FSRS as FSRS exposing (Rating(..))
import Expect
import Ops.Op exposing (Op, OpId(..), OpKind(..))
import Ops.OpsLog as OpsLog
import Random
import Test exposing (Test, describe, test)
import Time
import UUID exposing (UUID)


uuidFromSeed : Int -> UUID
uuidFromSeed seed =
    Random.step UUID.generator (Random.initialSeed seed) |> Tuple.first


op : Int -> Int -> OpKind -> Op
op seed millis kind =
    { id = OpId (uuidFromSeed seed)
    , timeStamp = Time.millisToPosix millis
    , opKind = kind
    }


now : Time.Posix
now =
    Time.millisToPosix 1000000


card1 : UUID
card1 =
    uuidFromSeed 101


card2 : UUID
card2 =
    uuidFromSeed 102


createCard : Int -> UUID -> Op
createCard millis id =
    op millis millis (CreateCard { id = id, front = "front", back = "back", source = Nothing })


suite : Test
suite =
    describe "Deck"
        [ test "a freshly created card is immediately due" <|
            \_ ->
                let
                    deck =
                        Deck.fromOpsLog Time.utc 0.9 (OpsLog.fromList [ createCard 1 card1 ])
                in
                Deck.nextDue Time.utc 20 now OpsLog.emptyOpsLog deck
                    |> Maybe.map .id
                    |> Expect.equal (Just card1)
        , test "a deleted card is never returned" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , op 2 2 (DeleteCard card1)
                            ]

                    deck =
                        Deck.fromOpsLog Time.utc 0.9 opsLog
                in
                Deck.nextDue Time.utc 20 now opsLog deck |> Expect.equal Nothing
        , test "among several due cards, the earliest-due one is picked first" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , createCard 2 card2
                            , op 3 3 (DeferCard { id = card1, days = 5 })
                            ]

                    deck =
                        Deck.fromOpsLog Time.utc 0.9 opsLog
                in
                Deck.nextDue Time.utc 20 now opsLog deck
                    |> Maybe.map .id
                    |> Expect.equal (Just card2)
        , test "once the daily new-card limit is hit, only already-introduced cards are offered" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , createCard 2 card2
                            , op 3 3 (ReviewCard { id = card2, rating = Good })
                            ]

                    deck =
                        Deck.fromOpsLog Time.utc 0.9 opsLog
                in
                Deck.nextDue Time.utc 1 now opsLog deck
                    |> Maybe.map .id
                    |> Expect.equal (Just card2)
        , test "introducedCardIds only counts cards with at least one review" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , createCard 2 card2
                            , op 3 3 (ReviewCard { id = card2, rating = Good })
                            ]

                    introduced =
                        Deck.introducedCardIds opsLog

                    asCard id =
                        { id = id, front = "", back = "", fsrs = FSRS.initialState now, steps = Nothing, source = Nothing }
                in
                ( Deck.isIntroduced introduced (asCard card1), Deck.isIntroduced introduced (asCard card2) )
                    |> Expect.equal ( False, True )
        , test "newCardsToday counts each card's first review only once" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , op 2 2 (ReviewCard { id = card1, rating = Again })
                            , op 3 3 (ReviewCard { id = card1, rating = Good })
                            ]
                in
                Deck.newCardsToday Time.utc now opsLog |> Expect.equal 1
        , test "a learning card that is due comes before a review card due earlier" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , createCard 2 card2
                            , op 3 3 (ReviewCard { id = card1, rating = Easy })
                            , op 4 (10 * 86400000) (ReviewCard { id = card2, rating = Good })
                            ]

                    at =
                        Time.millisToPosix (400 * 86400000)
                in
                Deck.nextDue Time.utc 20 at opsLog (Deck.fromOpsLog Time.utc 0.9 opsLog)
                    |> Maybe.map .id
                    |> Expect.equal (Just card2)
        , test "with nothing due, a learning card is shown up to twenty minutes early" <|
            \_ ->
                let
                    opsLog =
                        OpsLog.fromList
                            [ createCard 1 card1
                            , op 2 2 (ReviewCard { id = card1, rating = Good })
                            ]

                    deck =
                        Deck.fromOpsLog Time.utc 0.9 opsLog
                in
                ( Deck.nextDue Time.utc 20 (Time.millisToPosix 3) opsLog deck |> Maybe.map .id
                , Deck.nextDue Time.utc 20 (Time.millisToPosix 2) OpsLog.emptyOpsLog (Deck.fromOpsLog Time.utc 0.9 (OpsLog.fromList [ createCard 1 card1, op 2 2 (ReviewCard { id = card1, rating = Easy }) ]))
                )
                    |> Expect.equal ( Just card1, Nothing )
        ]
