module Ops.Op exposing (Change, Op, OpId(..), OpKind(..), Stamp, encoder, idString, listDecoder, stamp)

import Deck.Card exposing (CardId, Source)
import Deck.FSRS exposing (Rating(..))
import Iso8601
import Json.Decode as Decode
import Json.Encode as Encode
import Random
import Time exposing (Posix)
import UUID exposing (UUID)


type alias Op =
    { id : OpId
    , timeStamp : Posix
    , opKind : OpKind
    }


type alias Stamp =
    { now : Posix
    , cardId : CardId
    }


type alias Change =
    Stamp -> OpKind


stamp : Random.Seed -> Posix -> Change -> ( Op, Random.Seed )
stamp seed now change =
    let
        ( ( opId, cardId ), next ) =
            Random.step (Random.pair UUID.generator UUID.generator) seed
    in
    ( { id = OpId opId, timeStamp = now, opKind = change { now = now, cardId = cardId } }, next )


type OpId
    = OpId UUID


idString : Op -> String
idString op =
    let
        (OpId uuid) =
            op.id
    in
    UUID.toString uuid


type OpKind
    = CreateCard
        { id : CardId
        , front : String
        , back : String
        , source : Maybe Source
        }
    | EditCard
        { id : CardId
        , front : String
        , back : String
        , source : Maybe Source
        }
    | DeleteCard CardId
    | ReviewCard
        { id : CardId
        , rating : Rating
        }
    | ResetToLearning CardId
    | DeferCard { id : CardId, days : Int }
    | PlaceCard { id : CardId, at : Posix }
    | SetPreamble String
    | SetRetention Int
    | SetDailyNewLimit Int
    | SetDeferDays Int
    | AddImage { id : String, data : String }


listDecoder : Decode.Decoder (List Op)
listDecoder =
    Decode.list Decode.value
        |> Decode.map (List.filterMap (Decode.decodeValue decoder >> Result.toMaybe))


decoder : Decode.Decoder Op
decoder =
    Decode.map3 Op
        (Decode.field "id" uuidDecoder |> Decode.map OpId)
        (Decode.field "created_at" Iso8601.decoder)
        (Decode.field "entry" opKindDecoder)


uuidDecoder : Decode.Decoder UUID
uuidDecoder =
    Decode.string
        |> Decode.andThen
            (\str ->
                case UUID.fromString str of
                    Ok uuid ->
                        Decode.succeed uuid

                    Err _ ->
                        Decode.fail ("Invalid UUID: " ++ str)
            )


opKindDecoder : Decode.Decoder OpKind
opKindDecoder =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "CreateCard" ->
                        Decode.map4
                            (\id front back source -> CreateCard { id = id, front = front, back = back, source = source })
                            (Decode.field "id" uuidDecoder)
                            (Decode.field "front" Decode.string)
                            (Decode.field "back" Decode.string)
                            (Decode.maybe (Decode.field "source" sourceDecoder))

                    "EditCard" ->
                        Decode.map4
                            (\id front back source -> EditCard { id = id, front = front, back = back, source = source })
                            (Decode.field "id" uuidDecoder)
                            (Decode.field "front" Decode.string)
                            (Decode.field "back" Decode.string)
                            (Decode.maybe (Decode.field "source" sourceDecoder))

                    "DeleteCard" ->
                        Decode.map DeleteCard (Decode.field "id" uuidDecoder)

                    "ResetToLearning" ->
                        Decode.map ResetToLearning (Decode.field "id" uuidDecoder)

                    "DeferCard" ->
                        Decode.map2
                            (\id days -> DeferCard { id = id, days = days })
                            (Decode.field "id" uuidDecoder)
                            (Decode.field "days" Decode.int)

                    "PlaceCard" ->
                        Decode.map2
                            (\id at -> PlaceCard { id = id, at = at })
                            (Decode.field "id" uuidDecoder)
                            (Decode.field "at" Iso8601.decoder)

                    "ReviewCard" ->
                        Decode.map2
                            (\id rating -> ReviewCard { id = id, rating = rating })
                            (Decode.field "id" uuidDecoder)
                            (Decode.field "rating" ratingDecoder)

                    "SetPreamble" ->
                        Decode.map SetPreamble (Decode.field "preamble" Decode.string)

                    "SetRetention" ->
                        Decode.map SetRetention (Decode.field "retentionPercent" Decode.int)

                    "SetDailyNewLimit" ->
                        Decode.map SetDailyNewLimit (Decode.field "dailyNewLimit" Decode.int)

                    "SetDeferDays" ->
                        Decode.map SetDeferDays (Decode.field "deferDays" Decode.int)

                    "AddImage" ->
                        Decode.map2
                            (\id data -> AddImage { id = id, data = data })
                            (Decode.field "id" Decode.string)
                            (Decode.field "data" Decode.string)

                    other ->
                        Decode.fail ("Unknown op kind: " ++ other)
            )


sourceDecoder : Decode.Decoder Source
sourceDecoder =
    Decode.map4 Source
        (Decode.field "path" Decode.string)
        (Decode.field "hash" Decode.string)
        (Decode.field "page" Decode.int)
        (Decode.field "quote" Decode.string)


sourceEncoder : Source -> Encode.Value
sourceEncoder { path, hash, page, quote } =
    Encode.object
        [ ( "path", Encode.string path )
        , ( "hash", Encode.string hash )
        , ( "page", Encode.int page )
        , ( "quote", Encode.string quote )
        ]


ratingDecoder : Decode.Decoder Rating
ratingDecoder =
    Decode.string
        |> Decode.andThen
            (\str ->
                case str of
                    "Again" ->
                        Decode.succeed Again

                    "Hard" ->
                        Decode.succeed Hard

                    "Good" ->
                        Decode.succeed Good

                    "Easy" ->
                        Decode.succeed Easy

                    other ->
                        Decode.fail ("Unknown rating: " ++ other)
            )


encoder : Op -> Encode.Value
encoder op =
    let
        (OpId uuid) =
            op.id
    in
    Encode.object
        [ ( "id", uuidEncoder uuid )
        , ( "created_at", Iso8601.encode op.timeStamp )
        , ( "entry", opKindEncoder op.opKind )
        ]


opKindEncoder : OpKind -> Encode.Value
opKindEncoder opKind =
    case opKind of
        CreateCard { id, front, back, source } ->
            Encode.object
                ([ ( "kind", Encode.string "CreateCard" )
                 , ( "id", uuidEncoder id )
                 , ( "front", Encode.string front )
                 , ( "back", Encode.string back )
                 ]
                    ++ (case source of
                            Just s ->
                                [ ( "source", sourceEncoder s ) ]

                            Nothing ->
                                []
                       )
                )

        EditCard { id, front, back, source } ->
            Encode.object
                ([ ( "kind", Encode.string "EditCard" )
                 , ( "id", uuidEncoder id )
                 , ( "front", Encode.string front )
                 , ( "back", Encode.string back )
                 ]
                    ++ (case source of
                            Just s ->
                                [ ( "source", sourceEncoder s ) ]

                            Nothing ->
                                []
                       )
                )

        DeleteCard id ->
            Encode.object
                [ ( "kind", Encode.string "DeleteCard" )
                , ( "id", uuidEncoder id )
                ]

        ResetToLearning id ->
            Encode.object
                [ ( "kind", Encode.string "ResetToLearning" )
                , ( "id", uuidEncoder id )
                ]

        DeferCard { id, days } ->
            Encode.object
                [ ( "kind", Encode.string "DeferCard" )
                , ( "id", uuidEncoder id )
                , ( "days", Encode.int days )
                ]

        PlaceCard { id, at } ->
            Encode.object
                [ ( "kind", Encode.string "PlaceCard" )
                , ( "id", uuidEncoder id )
                , ( "at", Iso8601.encode at )
                ]

        ReviewCard { id, rating } ->
            Encode.object
                [ ( "kind", Encode.string "ReviewCard" )
                , ( "id", uuidEncoder id )
                , ( "rating", ratingEncoder rating )
                ]

        SetPreamble preamble ->
            Encode.object
                [ ( "kind", Encode.string "SetPreamble" )
                , ( "preamble", Encode.string preamble )
                ]

        SetRetention retentionPercent ->
            Encode.object
                [ ( "kind", Encode.string "SetRetention" )
                , ( "retentionPercent", Encode.int retentionPercent )
                ]

        SetDailyNewLimit dailyNewLimit ->
            Encode.object
                [ ( "kind", Encode.string "SetDailyNewLimit" )
                , ( "dailyNewLimit", Encode.int dailyNewLimit )
                ]

        SetDeferDays deferDays ->
            Encode.object
                [ ( "kind", Encode.string "SetDeferDays" )
                , ( "deferDays", Encode.int deferDays )
                ]

        AddImage { id, data } ->
            Encode.object
                [ ( "kind", Encode.string "AddImage" )
                , ( "id", Encode.string id )
                , ( "data", Encode.string data )
                ]


uuidEncoder : UUID -> Encode.Value
uuidEncoder =
    UUID.toString >> Encode.string


ratingEncoder : Rating -> Encode.Value
ratingEncoder rating =
    Encode.string
        (case rating of
            Again ->
                "Again"

            Hard ->
                "Hard"

            Good ->
                "Good"

            Easy ->
                "Easy"
        )
