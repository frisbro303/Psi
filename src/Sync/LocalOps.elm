module Sync.LocalOps exposing (Model, Msg(..), SyncStatus(..), init, insertNewOp, log, reload, requestSync, sessionCleared, sessionEstablished, subscriptions, update)

import Http
import Json.Decode as Decode
import Local.Db as Db
import Ops.Op exposing (Op)
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Sync.Session exposing (Session)
import Sync.Supabase as Supabase
import Sync.Sync as Sync
import Time


type alias Model =
    { log : OpsLog
    , cursor : Maybe Int
    }


type Msg
    = LocalOpsLoaded (Result Decode.Error OpsLog)
    | SyncTick
    | CursorLoaded Int
    | GotRemoteOps (Result Http.Error ( List Int, OpsLog ))
    | PendingOpsLoaded (Result Decode.Error OpsLog)
    | GotPushResult Bool OpsLog (Result Http.Error ())
    | ImportedOps OpsLog


syncIntervalMs : Float
syncIntervalMs =
    15000


init : ( Model, Cmd Msg )
init =
    ( { log = OpsLog.emptyOpsLog, cursor = Nothing }, Db.requestOps )


log : Model -> OpsLog
log =
    .log


reload : Cmd Msg
reload =
    Db.requestOps


insertNewOp : Maybe Session -> Op -> Model -> ( Model, Cmd Msg )
insertNewOp session op model =
    ( { model | log = OpsLog.insert op model.log }
    , Cmd.batch [ Db.insertLocalOp op, push session False (OpsLog.fromList [ op ]) ]
    )


push : Maybe Session -> Bool -> OpsLog -> Cmd Msg
push session more ops =
    case session of
        Just activeSession ->
            Sync.appendOps activeSession ops (GotPushResult more ops)

        Nothing ->
            Cmd.none


pushPending : Maybe Session -> OpsLog -> Cmd Msg
pushPending session pending =
    let
        ops =
            OpsLog.toList pending
    in
    if List.isEmpty ops then
        Cmd.none

    else
        push session (List.length ops > Sync.pageSize) (OpsLog.fromList (List.take Sync.pageSize ops))


sessionEstablished : Cmd Msg
sessionEstablished =
    Db.requestSyncCursor Supabase.url


requestSync : Maybe Session -> Model -> Cmd Msg
requestSync session model =
    case ( session, model.cursor ) of
        ( Just activeSession, Just cursor ) ->
            Cmd.batch [ Sync.fetchOpsAfter activeSession cursor GotRemoteOps, Db.requestPendingOps (Sync.pageSize + 1) ]

        ( Just _, Nothing ) ->
            Db.requestSyncCursor Supabase.url

        ( Nothing, _ ) ->
            Cmd.none


sessionCleared : Model -> ( Model, Cmd Msg )
sessionCleared model =
    ( { model | cursor = Nothing }, Cmd.none )


type SyncStatus
    = NoStatusChange
    | SyncFailed String
    | SessionExpired
    | SyncSucceeded


update : Maybe Session -> Msg -> Model -> ( Model, Cmd Msg, SyncStatus )
update session msg model =
    case msg of
        LocalOpsLoaded (Ok ops) ->
            ( { model | log = OpsLog.merge ops model.log }, Cmd.none, NoStatusChange )

        LocalOpsLoaded (Err error) ->
            ( model, Cmd.none, SyncFailed ("Couldn't load saved cards: " ++ Decode.errorToString error) )

        SyncTick ->
            ( model, requestSync session model, NoStatusChange )

        CursorLoaded cursor ->
            let
                withCursor =
                    { model | cursor = Just cursor }
            in
            ( withCursor, requestSync session withCursor, NoStatusChange )

        GotRemoteOps (Ok ( seqs, remoteOps )) ->
            let
                cursor =
                    List.maximum seqs
                        |> Maybe.map (max (Maybe.withDefault 0 model.cursor))
                        |> Maybe.withDefault (Maybe.withDefault 0 model.cursor)

                pulled =
                    { model | log = OpsLog.merge remoteOps model.log, cursor = Just cursor }
            in
            ( pulled
            , Cmd.batch
                [ Db.insertSyncedOps remoteOps
                , if Just cursor /= model.cursor then
                    Db.setSyncCursor cursor

                  else
                    Cmd.none
                , case session of
                    Just activeSession ->
                        if List.length seqs >= Sync.pageSize then
                            Sync.fetchOpsAfter activeSession cursor GotRemoteOps

                        else
                            Cmd.none

                    Nothing ->
                        Cmd.none
                ]
            , SyncSucceeded
            )

        GotRemoteOps (Err error) ->
            ( model, Cmd.none, classifyError error )

        PendingOpsLoaded (Ok pendingOps) ->
            ( model, pushPending session pendingOps, NoStatusChange )

        PendingOpsLoaded (Err error) ->
            ( model, Cmd.none, SyncFailed ("Couldn't read pending changes: " ++ Decode.errorToString error) )

        GotPushResult more pushedOps (Ok ()) ->
            ( model
            , Cmd.batch
                [ Db.markSynced pushedOps
                , if more then
                    Db.requestPendingOps (Sync.pageSize + 1)

                  else
                    Cmd.none
                ]
            , SyncSucceeded
            )

        GotPushResult _ _ (Err error) ->
            ( model, Cmd.none, classifyError error )

        ImportedOps importedOps ->
            let
                toInsert =
                    OpsLog.diff importedOps model.log
            in
            ( { model | log = OpsLog.merge importedOps model.log }
            , Cmd.batch [ Db.insertLocalOps toInsert, push session False toInsert ]
            , NoStatusChange
            )


classifyError : Http.Error -> SyncStatus
classifyError error =
    case error of
        Http.BadStatus 401 ->
            SessionExpired

        _ ->
            SyncFailed (describeHttpError error)


describeHttpError : Http.Error -> String
describeHttpError error =
    case error of
        Http.BadUrl _ ->
            "Sync failed: bad URL"

        Http.Timeout ->
            "Sync timed out"

        Http.NetworkError ->
            "Sync failed: no network connection"

        Http.BadStatus code ->
            "Sync failed (" ++ String.fromInt code ++ ")"

        Http.BadBody _ ->
            "Sync failed: unexpected response"


subscriptions : Maybe Session -> Sub Msg
subscriptions session =
    Sub.batch
        [ Db.opsLoaded LocalOpsLoaded
        , Db.pendingOpsLoaded PendingOpsLoaded
        , Db.syncCursorLoaded CursorLoaded
        , case session of
            Just _ ->
                Time.every syncIntervalMs (always SyncTick)

            Nothing ->
                Sub.none
        ]
