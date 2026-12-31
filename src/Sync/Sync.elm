module Sync.Sync exposing (appendOps, fetchOpsSince)

import Http
import Iso8601
import Json.Decode as Decode
import Json.Encode as Encode
import Ops.Op as Op
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Sync.Session exposing (Session)
import Sync.Supabase as Supabase
import Time
import Url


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


fetchOpsSince : Session -> Maybe Time.Posix -> (Result Http.Error OpsLog -> msg) -> Cmd msg
fetchOpsSince session since toMsg =
    let
        cursor =
            case since of
                Just cutoff ->
                    "&created_at=gt." ++ Url.percentEncode (Iso8601.fromTime cutoff)

                Nothing ->
                    ""
    in
    opsLogRequest session
        { method = "GET"
        , path = "?select=*&order=created_at.asc" ++ cursor
        , extraHeaders = []
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.map OpsLog.fromList Op.listDecoder)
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
