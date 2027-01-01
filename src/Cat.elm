module Cat exposing (view)

import Html exposing (Html, div)
import Html.Attributes exposing (class)
import Svg exposing (Svg)
import Svg.Attributes as SA


view : Html msg
view =
    div [ class "cat-walk" ]
        [ div [ class "cat-walker" ]
            [ Svg.svg [ SA.class "cat", SA.viewBox "0 0 120 72" ]
                [ Svg.path [ SA.class "cat-tail", SA.d "M24 34 C10 32, 4 18, 12 6" ] []
                , leg "cat-leg cat-leg-a" 30
                , leg "cat-leg cat-leg-b" 38
                , leg "cat-leg cat-leg-b" 68
                , leg "cat-leg cat-leg-a" 76
                , Svg.ellipse [ SA.class "cat-fur", SA.cx "52", SA.cy "38", SA.rx "30", SA.ry "13" ] []
                , Svg.g [ SA.class "cat-head" ]
                    [ Svg.polygon [ SA.class "cat-fur", SA.points "78,22 80,8 88,17" ] []
                    , Svg.polygon [ SA.class "cat-fur", SA.points "90,17 98,8 99,23" ] []
                    , Svg.polygon [ SA.class "cat-ear", SA.points "80.5,18 81.5,11 85.5,16" ] []
                    , Svg.polygon [ SA.class "cat-ear", SA.points "92,16 96.5,11 97,19" ] []
                    , Svg.circle [ SA.class "cat-fur", SA.cx "89", SA.cy "28", SA.r "12" ] []
                    , Svg.ellipse [ SA.class "cat-eye", SA.cx "85", SA.cy "26", SA.rx "2", SA.ry "2.4" ] []
                    , Svg.ellipse [ SA.class "cat-eye", SA.cx "94", SA.cy "26", SA.rx "2", SA.ry "2.4" ] []
                    , Svg.path [ SA.class "cat-nose", SA.d "M88 31 L91 31 L89.5 33 Z" ] []
                    , whisker "M92 32 L108 29"
                    , whisker "M92 33.5 L108 34"
                    , whisker "M86 32 L78 30.5"
                    , whisker "M86 33.5 L78 34"
                    ]
                ]
            ]
        ]


leg : String -> Float -> Svg msg
leg cls x =
    Svg.rect
        [ SA.class cls
        , SA.x (String.fromFloat x)
        , SA.y "44"
        , SA.width "6"
        , SA.height "22"
        , SA.rx "3"
        ]
        []


whisker : String -> Svg msg
whisker d =
    Svg.path [ SA.class "cat-whisker", SA.d d ] []
