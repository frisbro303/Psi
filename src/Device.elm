module Device exposing (Device, decodeFromStore, default, request, save)

import Json.Decode as Decode
import Json.Encode as Encode
import Local.Store as Store
import Deck.Settings as Settings
import Theme exposing (Theme)


type alias Device =
    { theme : Theme
    , preamble : Maybe String
    , before : Settings.Settings
    }


default : Device
default =
    { theme = Theme.System
    , preamble = Nothing
    , before = Settings.default
    }


key : String
key =
    "settings"


request : Cmd msg
request =
    Store.get key


save : Device -> Cmd msg
save device =
    Store.set key
        (Encode.object
            ([ ( "theme", Encode.string (Theme.toString device.theme) )
             , ( "retentionPercent", Encode.int device.before.retentionPercent )
             , ( "dailyNewLimit", Encode.int device.before.dailyNewLimit )
             , ( "deferDays", Encode.int device.before.deferDays )
             ]
                ++ (case device.preamble of
                        Just preamble ->
                            [ ( "preamble", Encode.string preamble ) ]

                        Nothing ->
                            []
                   )
            )
        )


decodeFromStore : String -> Decode.Value -> Maybe Device
decodeFromStore loadedKey value =
    if loadedKey == key then
        Decode.decodeValue decoder value |> Result.toMaybe

    else
        Nothing


decoder : Decode.Decoder Device
decoder =
    let
        field name fieldDecoder fallback =
            Decode.maybe (Decode.field name fieldDecoder) |> Decode.map (Maybe.withDefault fallback)
    in
    Decode.map5
        (\theme preamble retentionPercent dailyNewLimit deferDays ->
            { theme = Theme.fromString theme
            , preamble = preamble
            , before = { retentionPercent = retentionPercent, dailyNewLimit = dailyNewLimit, deferDays = deferDays }
            }
        )
        (field "theme" Decode.string "system")
        (Decode.maybe (Decode.field "preamble" Decode.string))
        (field "retentionPercent" Decode.int Settings.default.retentionPercent)
        (field "dailyNewLimit" Decode.int Settings.default.dailyNewLimit)
        (field "deferDays" Decode.int Settings.default.deferDays)
