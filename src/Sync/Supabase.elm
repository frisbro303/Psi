module Sync.Supabase exposing (request, unitResponse, url)

import Http
import Json.Decode as Decode


url : String
url =
    "https://vnezfrcvmwwbyazzodxu.supabase.co"


anonKey : String
anonKey =
    "sb_publishable_petq_FM4tgLWba5UGtQYcQ_t5e8PeQV"


request : { method : String, path : String, accessToken : Maybe String, headers : List Http.Header, body : Http.Body, expect : Http.Expect msg } -> Cmd msg
request config =
    Http.request
        { method = config.method
        , headers =
            Http.header "apikey" anonKey
                :: (config.accessToken
                        |> Maybe.map (\token -> [ Http.header "Authorization" ("Bearer " ++ token) ])
                        |> Maybe.withDefault []
                   )
                ++ config.headers
        , url = url ++ config.path
        , body = config.body
        , expect = config.expect
        , timeout = Nothing
        , tracker = Nothing
        }


unitResponse : Http.Response String -> Result String ()
unitResponse response =
    case response of
        Http.BadStatus_ metadata body ->
            let
                fallback =
                    "Request failed (" ++ String.fromInt metadata.statusCode ++ ")"
            in
            Decode.decodeString
                (Decode.oneOf
                    [ Decode.field "msg" Decode.string
                    , Decode.field "error_code" Decode.string
                    ]
                )
                body
                |> Result.withDefault fallback
                |> Err

        Http.GoodStatus_ _ _ ->
            Ok ()

        Http.BadUrl_ _ ->
            Err "Bad URL"

        Http.Timeout_ ->
            Err "Request timed out"

        Http.NetworkError_ ->
            Err "Network error"
