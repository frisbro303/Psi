module Context exposing (Context, fromLog)

import Deck.Settings as Settings exposing (Settings)
import Device exposing (Device)
import Dict exposing (Dict)
import Ops.Op exposing (OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)
import Time


type alias Context =
    { log : OpsLog
    , settings : Settings
    , preamble : String
    , images : Dict String String
    , zone : Time.Zone
    }


fromLog : Time.Zone -> Device -> OpsLog -> Context
fromLog zone device log =
    { zone = zone
    , log = log
    , settings = Settings.fromOpsLog device.before log
    , preamble =
        case device.preamble of
            Just preamble ->
                preamble

            Nothing ->
                latestPreamble log |> Maybe.withDefault ""
    , images = OpsLog.latestImages log
    }


latestPreamble : OpsLog -> Maybe String
latestPreamble log =
    OpsLog.foldl
        (\op latest ->
            case op.opKind of
                SetPreamble preamble ->
                    Just preamble

                _ ->
                    latest
        )
        Nothing
        log
