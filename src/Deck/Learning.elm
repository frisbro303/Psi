module Deck.Learning exposing (Steps, again, first, good, hard, learnAhead, minute)


minute : Int
minute =
    60000


learnAhead : Int
learnAhead =
    20 * minute


type alias Steps =
    { relearning : Bool
    , left : Int
    }


delays : Bool -> List Int
delays relearning =
    if relearning then
        [ 10 * minute ]

    else
        [ minute, 10 * minute ]


first : Bool -> Steps
first relearning =
    { relearning = relearning, left = List.length (delays relearning) }


at : Steps -> Int
at steps =
    List.length (delays steps.relearning) - steps.left


delayAt : Steps -> Maybe Int
delayAt steps =
    List.drop (at steps) (delays steps.relearning) |> List.head


again : Bool -> Maybe ( Int, Steps )
again relearning =
    let
        steps =
            first relearning
    in
    delayAt steps |> Maybe.map (\delay -> ( delay, steps ))


hard : Steps -> Maybe Int
hard steps =
    case ( at steps, delays steps.relearning ) of
        ( 0, one :: two :: _ ) ->
            Just ((one + two) // 2)

        ( 0, [ one ] ) ->
            Just (min (one * 3 // 2) (one + 1440 * minute))

        _ ->
            delayAt steps


good : Steps -> Maybe ( Int, Steps )
good steps =
    if steps.left > 1 then
        let
            next =
                { steps | left = steps.left - 1 }
        in
        delayAt next |> Maybe.map (\delay -> ( delay, next ))

    else
        Nothing
