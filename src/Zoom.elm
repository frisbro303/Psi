port module Zoom exposing (applied, closer, further, reset, set)


port setZoomPort : Float -> Cmd msg


port zoomAppliedPort : (() -> msg) -> Sub msg


levels : List Float
levels =
    [ 0.5, 0.67, 0.75, 0.8, 0.9, 1, 1.1, 1.25, 1.5, 1.75, 2 ]


closer : Float -> Float
closer zoom =
    List.filter (\level -> level > zoom + 0.001) levels |> List.head |> Maybe.withDefault zoom


further : Float -> Float
further zoom =
    List.filter (\level -> level < zoom - 0.001) levels |> List.reverse |> List.head |> Maybe.withDefault zoom


reset : Float -> Float
reset _ =
    1


set : Float -> Cmd msg
set =
    setZoomPort


applied : msg -> Sub msg
applied msg =
    zoomAppliedPort (\_ -> msg)
