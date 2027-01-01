port module Ai exposing (Draft, ModelStatus(..), PageDrafted, Streamed(..), cancel, draft, drafted, modelChanged, pageDrafted, pdfDropped, readPdf, retryDownload, select, split)

import Json.Decode as Decode


port aiDraftPort : { text : String, preamble : String } -> Cmd msg


port aiSplitPort : { front : String, back : String, preamble : String } -> Cmd msg


port aiPdfPort : { path : String, preamble : String } -> Cmd msg


port aiSelectPort : String -> Cmd msg


port aiCancelPort : () -> Cmd msg


port aiDownloadPort : () -> Cmd msg


port aiModelPort : (Decode.Value -> msg) -> Sub msg


port aiDraftedPort : (Decode.Value -> msg) -> Sub msg


port aiPageDraftedPort : (Decode.Value -> msg) -> Sub msg


port pdfDroppedPort : (String -> msg) -> Sub msg


type ModelStatus
    = Unknown
    | Missing
    | Downloading Int Int
    | Ready
    | Failed String


type alias Draft =
    { front : String
    , back : String
    , quote : String
    }


type Streamed
    = Card Draft
    | Finished (Maybe String)


type alias PageDrafted =
    { path : String
    , hash : String
    , page : Int
    , pages : Int
    , cards : List Draft
    , error : Maybe String
    , done : Bool
    }


draft : String -> String -> Cmd msg
draft preamble text =
    aiDraftPort { text = text, preamble = preamble }


split : String -> { a | front : String, back : String } -> Cmd msg
split preamble card =
    aiSplitPort { front = card.front, back = card.back, preamble = preamble }


readPdf : String -> String -> Cmd msg
readPdf preamble path =
    aiPdfPort { path = path, preamble = preamble }


select : String -> Cmd msg
select =
    aiSelectPort


cancel : Cmd msg
cancel =
    aiCancelPort ()


retryDownload : Cmd msg
retryDownload =
    aiDownloadPort ()


modelChanged : (ModelStatus -> msg) -> Sub msg
modelChanged toMsg =
    aiModelPort (Decode.decodeValue statusDecoder >> Result.withDefault Unknown >> toMsg)


drafted : (Streamed -> msg) -> Sub msg
drafted toMsg =
    aiDraftedPort
        (Decode.decodeValue
            (Decode.oneOf
                [ Decode.field "card" draftDecoder |> Decode.map Card
                , Decode.field "error" Decode.string |> Decode.map (Just >> Finished)
                , Decode.succeed (Finished Nothing)
                ]
            )
            >> Result.withDefault (Finished (Just "Psi couldn't read the model's answer."))
            >> toMsg
        )


pageDrafted : (PageDrafted -> msg) -> Sub msg
pageDrafted toMsg =
    aiPageDraftedPort
        (Decode.decodeValue pageDecoder
            >> Result.withDefault { path = "", hash = "", page = 0, pages = 0, cards = [], error = Just "Psi couldn't read the model's progress.", done = True }
            >> toMsg
        )


pdfDropped : (String -> msg) -> Sub msg
pdfDropped =
    pdfDroppedPort


statusDecoder : Decode.Decoder ModelStatus
statusDecoder =
    Decode.field "state" Decode.string
        |> Decode.andThen
            (\state ->
                case state of
                    "missing" ->
                        Decode.succeed Missing

                    "downloading" ->
                        Decode.map2 Downloading (Decode.field "received" Decode.int) (Decode.field "total" Decode.int)

                    "ready" ->
                        Decode.succeed Ready

                    "failed" ->
                        Decode.map Failed (Decode.field "error" Decode.string)

                    _ ->
                        Decode.succeed Unknown
            )


draftDecoder : Decode.Decoder Draft
draftDecoder =
    Decode.map3 Draft
        (Decode.field "front" Decode.string)
        (Decode.field "back" Decode.string)
        (Decode.oneOf [ Decode.field "quote" Decode.string, Decode.succeed "" ])


pageDecoder : Decode.Decoder PageDrafted
pageDecoder =
    Decode.map7 PageDrafted
        (Decode.field "path" Decode.string)
        (Decode.field "hash" Decode.string)
        (Decode.field "page" Decode.int)
        (Decode.field "pages" Decode.int)
        (Decode.field "cards" (Decode.list draftDecoder))
        (Decode.field "error" (Decode.nullable Decode.string))
        (Decode.field "done" Decode.bool)
