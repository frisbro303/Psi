port module DeepLink exposing (Link(..), opened)

import Dict
import Url


port deepLinkPort : (String -> msg) -> Sub msg


type Link
    = SignedIn String
    | Failed String
    | Unknown


opened : (Link -> msg) -> Sub msg
opened toMsg =
    deepLinkPort (parse >> toMsg)


parse : String -> Link
parse url =
    let
        fragment =
            case String.split "#" url of
                _ :: rest ->
                    String.join "#" rest

                [] ->
                    ""

        params =
            fragment
                |> String.split "&"
                |> List.filterMap
                    (\pair ->
                        case String.split "=" pair of
                            [ key, value ] ->
                                Just ( key, String.replace "+" " " value |> Url.percentDecode |> Maybe.withDefault value )

                            _ ->
                                Nothing
                    )
                |> Dict.fromList
    in
    case ( Dict.get "refresh_token" params, Dict.get "error_description" params ) of
        ( Just token, _ ) ->
            SignedIn token

        ( Nothing, Just description ) ->
            Failed description

        ( Nothing, Nothing ) ->
            Unknown
