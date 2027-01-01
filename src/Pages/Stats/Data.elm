module Pages.Stats.Data exposing
    ( DayCounts
    , Forecast
    , ForecastDay
    , History
    , HistoryDay
    , Projection
    , ProjectionDay
    , RatingTotals
    , Recall
    , RecallDay
    , Summary
    , forecast
    , history
    , projection
    , recall
    , retentionTotals
    , summarize
    )

import Date exposing (Date)
import Deck exposing (Deck)
import Deck.Card as Card
import Deck.FSRS as FSRS exposing (Rating(..))
import Dict exposing (Dict)
import Ops.Op exposing (OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Random
import Set
import Time


type alias Summary =
    { total : Int
    , due : Int
    , learning : Int
    , new : Int
    , dailyStreak : Int
    , retainedPercent : Maybe Int
    }


summarize : Time.Zone -> Int -> Time.Posix -> OpsLog -> Deck -> Summary
summarize zone dailyNewLimit now opsLog deck =
    let
        cards =
            Deck.toList deck

        ( newCards, reviewedCards ) =
            List.partition (\card -> FSRS.isNew card.fsrs) cards

        learningCards =
            List.filter Card.isLearning cards

        newLeftToday =
            max 0 (dailyNewLimit - Deck.newCardsToday zone now opsLog)

        ( dueNew, dueSeen ) =
            cards
                |> List.filter (Card.isDue now)
                |> List.partition (\card -> FSRS.isNew card.fsrs)

        dueCount =
            List.length dueSeen + min newLeftToday (List.length dueNew)

        retainedPercent =
            case reviewedCards of
                [] ->
                    Nothing

                _ ->
                    let
                        retrievabilityOf card =
                            FSRS.retrievability
                                (toFloat (max 0 (FSRS.elapsedDays zone card.fsrs.lastReview now)))
                                card.fsrs.stability
                    in
                    Just
                        (round
                            (100
                                * (List.map retrievabilityOf reviewedCards |> List.sum)
                                / toFloat (List.length reviewedCards)
                            )
                        )
    in
    { total = List.length cards
    , due = dueCount
    , learning = List.length learningCards
    , new = List.length newCards
    , dailyStreak = dailyStreak zone now opsLog
    , retainedPercent = retainedPercent
    }


dailyStreak : Time.Zone -> Time.Posix -> OpsLog -> Int
dailyStreak zone now opsLog =
    let
        reviewedDays =
            OpsLog.toList opsLog
                |> List.filterMap
                    (\op ->
                        case op.opKind of
                            ReviewCard _ ->
                                Just (dayNumber zone op.timeStamp)

                            _ ->
                                Nothing
                    )
                |> Set.fromList

        today =
            dayNumber zone now

        startDay =
            if Set.member today reviewedDays then
                today

            else
                today - 1

        countBack day =
            if Set.member day reviewedDays then
                1 + countBack (day - 1)

            else
                0
    in
    countBack startDay


dayNumber : Time.Zone -> Time.Posix -> Int
dayNumber zone t =
    Date.toRataDie (FSRS.dateOf zone t)


type alias DayCounts =
    { again : Int, hard : Int, good : Int, easy : Int }


emptyDayCounts : DayCounts
emptyDayCounts =
    { again = 0, hard = 0, good = 0, easy = 0 }


addRating : Rating -> DayCounts -> DayCounts
addRating rating counts =
    case rating of
        Again ->
            { counts | again = counts.again + 1 }

        Hard ->
            { counts | hard = counts.hard + 1 }

        Good ->
            { counts | good = counts.good + 1 }

        Easy ->
            { counts | easy = counts.easy + 1 }


type alias HistoryDay =
    { date : Date, counts : DayCounts }


type alias History =
    List HistoryDay


history : Time.Zone -> Time.Posix -> Int -> OpsLog -> History
history zone now days opsLog =
    let
        clampedDays =
            clamp 1 730 days

        today =
            FSRS.dateOf zone now

        byDay : Dict Int DayCounts
        byDay =
            OpsLog.toList opsLog
                |> List.filterMap
                    (\op ->
                        case op.opKind of
                            ReviewCard { rating } ->
                                Just ( Date.toRataDie (FSRS.dateOf zone op.timeStamp), rating )

                            _ ->
                                Nothing
                    )
                |> List.foldl
                    (\( day, rating ) acc ->
                        Dict.update day
                            (Maybe.withDefault emptyDayCounts >> addRating rating >> Just)
                            acc
                    )
                    Dict.empty
    in
    List.range 0 (clampedDays - 1)
        |> List.map
            (\offset ->
                let
                    day =
                        Date.add Date.Days (offset - (clampedDays - 1)) today
                in
                { date = day
                , counts = Dict.get (Date.toRataDie day) byDay |> Maybe.withDefault emptyDayCounts
                }
            )


type alias ForecastDay =
    { date : Date, count : Int }


type alias Forecast =
    List ForecastDay


forecast : Time.Zone -> Int -> Time.Posix -> OpsLog -> Deck -> Forecast
forecast zone days now opsLog deck =
    let
        clampedDays =
            clamp 1 730 days

        today =
            FSRS.dateOf zone now

        todayNum =
            Date.toRataDie today

        introduced =
            Deck.introducedCardIds opsLog

        byDay : Dict Int Int
        byDay =
            Deck.toList deck
                |> List.filter (Deck.isIntroduced introduced)
                |> List.map (\card -> max todayNum (Date.toRataDie (FSRS.dateOf zone card.fsrs.due)))
                |> List.foldl (\day acc -> Dict.update day (Maybe.withDefault 0 >> (+) 1 >> Just) acc) Dict.empty
    in
    List.range 0 (clampedDays - 1)
        |> List.map
            (\offset ->
                let
                    day =
                        Date.add Date.Days offset today
                in
                { date = day
                , count = Dict.get (Date.toRataDie day) byDay |> Maybe.withDefault 0
                }
            )


type alias RatingTotals =
    { again : Int, hard : Int, good : Int, easy : Int, total : Int }


retentionTotals : History -> RatingTotals
retentionTotals hist =
    let
        sumBy getter =
            List.sum (List.map (getter << .counts) hist)

        again =
            sumBy .again

        hard =
            sumBy .hard

        good =
            sumBy .good

        easy =
            sumBy .easy
    in
    { again = again, hard = hard, good = good, easy = easy, total = again + hard + good + easy }


type alias RecallDay =
    { date : Date, percent : Float }


type alias Recall =
    List RecallDay


recall : Time.Zone -> Float -> Int -> Int -> Time.Posix -> OpsLog -> Deck -> Recall
recall zone desiredRetention dailyNewLimit days now opsLog deck =
    let
        clampedDays =
            clamp 1 730 days

        today =
            FSRS.dateOf zone now

        todayNum =
            Date.toRataDie today

        introduced =
            Deck.introducedCardIds opsLog

        cards =
            Deck.toList deck

        total =
            toFloat (max 1 (List.length cards))

        dayOf t =
            Date.toRataDie (FSRS.dateOf zone t)

        started =
            cards
                |> List.filter (\card -> Deck.isIntroduced introduced card && card.fsrs.stability > 0)
                |> List.map
                    (\card ->
                        { stability = card.fsrs.stability
                        , difficulty = card.fsrs.difficulty
                        , last = dayOf card.fsrs.lastReview
                        , due = max todayNum (dayOf card.fsrs.due)
                        }
                    )

        waiting =
            List.length cards - List.length started

        interval stability =
            max 1 (round (FSRS.intervalDays desiredRetention stability))

        reviewOn day card =
            if card.due <= day then
                let
                    ( stability, difficulty ) =
                        FSRS.memory (Just ( card.stability, card.difficulty )) (toFloat (day - card.last)) Good
                in
                { stability = stability, difficulty = difficulty, last = day, due = day + interval stability }

            else
                card

        introduce day n =
            let
                ( stability, difficulty ) =
                    FSRS.memory Nothing 0 Good
            in
            List.repeat n { stability = stability, difficulty = difficulty, last = day, due = day + interval stability }

        step offset ( known, left, out ) =
            let
                day =
                    todayNum + offset

                quota =
                    if offset == 0 then
                        max 0 (dailyNewLimit - Deck.newCardsToday zone now opsLog)

                    else
                        dailyNewLimit

                fresh =
                    min left quota

                next =
                    List.map (reviewOn day) known ++ introduce day fresh

                recalled =
                    List.foldl (\card sum -> sum + FSRS.retrievability (toFloat (day - card.last)) card.stability) 0 next
            in
            ( next
            , left - fresh
            , { date = Date.add Date.Days offset today, percent = 100 * recalled / total } :: out
            )

        ( _, _, days_ ) =
            List.foldl step ( started, waiting, [] ) (List.range 0 (clampedDays - 1))
    in
    List.reverse days_


type alias ProjectionDay =
    { date : Date, new : Float, review : Float }


type alias Projection =
    List ProjectionDay


type alias Shares =
    { again : Float, hard : Float, good : Float, easy : Float }


type alias RatingShares =
    { learning : Shares, review : Shares }


isLearningState : Card.Card -> Bool
isLearningState card =
    FSRS.isNew card.fsrs || Card.isLearning card


ratingShares : Time.Zone -> Float -> OpsLog -> RatingShares
ratingShares zone desiredRetention opsLog =
    let
        zero =
            { again = 0, hard = 0, good = 0, easy = 0 }

        add rating s =
            case rating of
                Again ->
                    { s | again = s.again + 1 }

                Hard ->
                    { s | hard = s.hard + 1 }

                Good ->
                    { s | good = s.good + 1 }

                Easy ->
                    { s | easy = s.easy + 1 }

        tally op ( deck, learning, review ) =
            let
                next =
                    Deck.applyOp zone desiredRetention op deck
            in
            case op.opKind of
                ReviewCard { id, rating } ->
                    case Deck.getCard id deck of
                        Just card ->
                            if isLearningState card then
                                ( next, add rating learning, review )

                            else
                                ( next, learning, add rating review )

                        Nothing ->
                            ( next, learning, review )

                _ ->
                    ( next, learning, review )

        ( _, learningCounts, reviewCounts ) =
            OpsLog.foldl tally ( Deck.emptyDeck, zero, zero ) opsLog

        total s =
            s.again + s.hard + s.good + s.easy

        normalise s =
            { again = s.again / total s, hard = s.hard / total s, good = s.good / total s, easy = s.easy / total s }

        allGood =
            { again = 0, hard = 0, good = 1, easy = 0 }

        pick own other =
            if total own > 0 then
                normalise own

            else if total other > 0 then
                normalise other

            else
                allGood
    in
    { learning = pick learningCounts reviewCounts, review = pick reviewCounts learningCounts }


projectionRuns : Int
projectionRuns =
    20


projection : Time.Zone -> Float -> Int -> Int -> Time.Posix -> OpsLog -> Deck -> Projection
projection zone desiredRetention dailyNewLimit days now opsLog deck =
    let
        clampedDays =
            clamp 1 730 days

        today =
            FSRS.dateOf zone now

        todayNum =
            Date.toRataDie today

        shares =
            ratingShares zone desiredRetention opsLog

        introduced =
            Deck.introducedCardIds opsLog

        ( started, waiting ) =
            Deck.toList deck
                |> List.partition (Deck.isIntroduced introduced)

        dayOf t =
            Date.toRataDie (FSRS.dateOf zone t)

        bucket card =
            Dict.update (max todayNum (dayOf card.fsrs.due)) (Maybe.withDefault [] >> (::) card >> Just)

        startBuckets =
            List.foldl bucket Dict.empty started

        fresh =
            List.sortBy (\card -> Time.posixToMillis card.fsrs.due) waiting

        rate s =
            Random.map
                (\u ->
                    if u < s.again then
                        Again

                    else if u < s.again + s.hard then
                        Hard

                    else if u < s.again + s.hard + s.good then
                        Good

                    else
                        Easy
                )
                (Random.float 0 1)

        sessionOf day at ( card, count, seed ) =
            if count < 30 && dayOf card.fsrs.due <= day then
                let
                    t =
                        Time.millisToPosix (max (Time.posixToMillis at) (Time.posixToMillis card.fsrs.due))

                    ( rating, seed1 ) =
                        Random.step
                            (rate
                                (if isLearningState card then
                                    shares.learning

                                 else
                                    shares.review
                                )
                            )
                            seed
                in
                sessionOf day at ( Card.review zone desiredRetention t rating card, count + 1, seed1 )

            else
                ( card, count, seed )

        runDay offset ( ( buckets, left, seed ), out ) =
            let
                day =
                    todayNum + offset

                at =
                    Time.millisToPosix (Time.posixToMillis now + offset * 86400000)

                quota =
                    if offset == 0 then
                        max 0 (dailyNewLimit - Deck.newCardsToday zone now opsLog)

                    else
                        dailyNewLimit

                ( ready, notYet ) =
                    List.partition (\card -> dayOf card.fsrs.due <= day) left

                introducing =
                    List.take quota ready

                due =
                    Dict.get day buckets |> Maybe.withDefault []

                review card ( acc, reviews, s ) =
                    let
                        ( done, count, s1 ) =
                            sessionOf day at ( card, 0, s )
                    in
                    ( bucket done acc, reviews + count, s1 )

                ( afterDue, dueReviews, seed1 ) =
                    List.foldl review ( Dict.remove day buckets, 0, seed ) due

                ( afterNew, newReviews, seed2 ) =
                    List.foldl review ( afterDue, 0, seed1 ) introducing

                newCount =
                    List.length introducing
            in
            ( ( afterNew, List.drop quota ready ++ notYet, seed2 )
            , ( toFloat newCount, toFloat (dueReviews + newReviews - newCount) ) :: out
            )

        run r =
            List.foldl runDay ( ( startBuckets, fresh, Random.initialSeed (7919 * r + 1) ), [] ) (List.range 0 (clampedDays - 1))
                |> Tuple.second
                |> List.reverse

        runs =
            List.map run (List.range 1 projectionRuns)

        sumRuns =
            List.foldl (List.map2 (\( n1, r1 ) ( n2, r2 ) -> ( n1 + n2, r1 + r2 )))
                (List.repeat clampedDays ( 0, 0 ))
                runs

        k =
            toFloat projectionRuns
    in
    List.indexedMap
        (\offset ( n, r ) -> { date = Date.add Date.Days offset today, new = n / k, review = r / k })
        sumRuns
