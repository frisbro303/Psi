module Context exposing (Context, fromLog, refresh)

import Deck exposing (Deck)
import Deck.Settings as Settings exposing (Settings)
import Device exposing (Device)
import Dict exposing (Dict)
import Ops.Op exposing (Op, OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Time


type alias Context =
    { log : OpsLog
    , settings : Settings
    , preamble : String
    , images : Dict String String
    , zone : Time.Zone
    , deck : Deck
    , device : Device
    , logPreamble : Maybe String
    , lastKey : Maybe OpsLog.Key
    , size : Int
    }


fromLog : Time.Zone -> Device -> OpsLog -> Context
fromLog zone device log =
    let
        empty =
            { log = log
            , settings = device.before
            , preamble = ""
            , images = Dict.empty
            , zone = zone
            , deck = Deck.emptyDeck
            , device = device
            , logPreamble = Nothing
            , lastKey = Nothing
            , size = 0
            }

        retention =
            Settings.desiredRetention (Settings.fromOpsLog device.before log)

        read =
            List.foldl (step retention) empty (OpsLog.toList log)
    in
    finish { read | size = OpsLog.size log }


refresh : Device -> OpsLog -> Context -> Context
refresh device log context =
    if device.before /= context.device.before then
        fromLog context.zone device log

    else
        let
            newer =
                OpsLog.newerThan context.lastKey log

            size =
                OpsLog.size log

            retention =
                Settings.desiredRetention context.settings
        in
        if size /= context.size + List.length newer then
            fromLog context.zone device log

        else
            let
                read =
                    List.foldl (step retention) { context | log = log, device = device, size = size } newer
            in
            if Settings.desiredRetention read.settings == retention then
                finish read

            else
                fromLog context.zone device log


step : Float -> Op -> Context -> Context
step retention op context =
    { context
        | settings = Settings.applyOp op context.settings
        , deck = Deck.applyOp context.zone retention op context.deck
        , logPreamble =
            case op.opKind of
                SetPreamble preamble ->
                    Just preamble

                _ ->
                    context.logPreamble
        , images =
            case op.opKind of
                AddImage { id, data } ->
                    Dict.insert id data context.images

                _ ->
                    context.images
        , lastKey = Just (OpsLog.keyOf op)
    }


finish : Context -> Context
finish context =
    { context
        | preamble =
            case context.device.preamble of
                Just preamble ->
                    preamble

                Nothing ->
                    Maybe.withDefault "" context.logPreamble
    }
