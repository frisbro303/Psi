module Sea.Settings exposing (Settings, default, desiredRetention, fromOpsLog, latestPreamble)

import Ops.Op exposing (OpKind(..))
import Ops.OpsLog as OpsLog exposing (OpsLog)


type alias Settings =
    { retentionPercent : Int
    , dailyNewLimit : Int
    , deferDays : Int
    }


default : Settings
default =
    { retentionPercent = 90
    , dailyNewLimit = 20
    , deferDays = 2
    }


desiredRetention : Settings -> Float
desiredRetention settings =
    toFloat settings.retentionPercent / 100


fromOpsLog : Settings -> OpsLog -> Settings
fromOpsLog before opsLog =
    OpsLog.foldl
        (\op settings ->
            case op.opKind of
                SetRetention retentionPercent ->
                    { settings | retentionPercent = retentionPercent }

                SetDailyNewLimit dailyNewLimit ->
                    { settings | dailyNewLimit = dailyNewLimit }

                SetDeferDays deferDays ->
                    { settings | deferDays = deferDays }

                _ ->
                    settings
        )
        before
        opsLog


latestPreamble : OpsLog -> Maybe String
latestPreamble opsLog =
    OpsLog.foldl
        (\op latest ->
            case op.opKind of
                SetPreamble preamble ->
                    Just preamble

                _ ->
                    latest
        )
        Nothing
        opsLog
