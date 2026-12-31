module Device exposing (Device, decodeFromStore, default, request, save)

import Json.Decode as Decode
import Json.Encode as Encode
import Local.Store as Store
import Deck.Settings as Settings
import Theme exposing (Theme)


type alias Device =
    { theme : Theme
    , preamble : Maybe String
    , zoom : Float
    , before : Settings.Settings
    }


default : Device
default =
    { theme = Theme.System
    , preamble = Nothing
    , zoom = 1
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
             , ( "zoom", Encode.float device.zoom )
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
    Decode.map6
        (\theme preamble zoom retentionPercent dailyNewLimit deferDays ->
            { theme = Theme.fromString theme
            , preamble = preamble
            , zoom = zoom
            , before = { retentionPercent = retentionPercent, dailyNewLimit = dailyNewLimit, deferDays = deferDays }
            }
        )
        (field "theme" Decode.string "system")
        (Decode.maybe (Decode.field "preamble" Decode.string))
        (field "zoom" Decode.float 1)
        (field "retentionPercent" Decode.int Settings.default.retentionPercent)
        (field "dailyNewLimit" Decode.int Settings.default.dailyNewLimit)
        (field "deferDays" Decode.int Settings.default.deferDays)
