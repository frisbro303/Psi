module Sync.Sync exposing (appendOps, fetchOpsAfter, pageSize)

import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Ops.Op as Op
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Sync.Session exposing (Session)
import Sync.Supabase as Supabase


opsLogRequest : Session -> { method : String, path : String, extraHeaders : List Http.Header, body : Http.Body, expect : Http.Expect msg } -> Cmd msg
opsLogRequest session { method, path, extraHeaders, body, expect } =
    Supabase.request
        { method = method
        , path = "/rest/v1/ops_log" ++ path
        , accessToken = Just session.accessToken
        , headers = extraHeaders
        , body = body
        , expect = expect
        }


pageSize : Int
pageSize =
    500


fetchOpsAfter : Session -> Int -> (Result Http.Error ( List Int, OpsLog ) -> msg) -> Cmd msg
fetchOpsAfter session cursor toMsg =
    opsLogRequest session
        { method = "GET"
        , path = "?select=*&order=seq.asc&limit=" ++ String.fromInt pageSize ++ "&seq=gt." ++ String.fromInt cursor
        , extraHeaders = []
        , body = Http.emptyBody
        , expect =
            Http.expectJson toMsg
                (Decode.map2 Tuple.pair
                    (Decode.list (Decode.field "seq" Decode.int))
                    (Decode.map OpsLog.fromList Op.listDecoder)
                )
        }


appendOps : Session -> OpsLog -> (Result Http.Error () -> msg) -> Cmd msg
appendOps session ops toMsg =
    opsLogRequest session
        { method = "POST"
        , path = ""
        , extraHeaders = [ Http.header "Prefer" "resolution=ignore-duplicates" ]
        , body = Http.jsonBody (Encode.list Op.encoder (OpsLog.toList ops))
        , expect = Http.expectWhatever toMsg
        }
