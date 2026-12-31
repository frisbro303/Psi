module Typst.Field exposing (Field, Msg, highlight, init, subscriptions, update, view)

import Browser.Events
import Html exposing (Attribute, Html, div, text, textarea)
import Html.Attributes exposing (attribute, class, id, placeholder, spellcheck, style, value)
import Html.Events exposing (on, preventDefaultOn)
import Json.Decode as Decode
import Typst.Highlight as Highlight
import Typst.Port as Port


type alias Field =
    { id : String
    , height : Float
    , drag : Maybe Drag
    , scrollTop : Float
    , tree : Maybe Highlight.Node
    , seq : Int
    }


type alias Drag =
    { startY : Float
    , startHeight : Float
    }


minHeight : Float
minHeight =
    64


maxHeight : Float
maxHeight =
    480


init : String -> Float -> Field
init fieldId height =
    { id = fieldId
    , height = height
    , drag = Nothing
    , scrollTop = 0
    , tree = Nothing
    , seq = 0
    }


highlight : String -> Field -> ( Field, Cmd msg )
highlight source field =
    let
        next =
            { field | seq = field.seq + 1 }
    in
    ( next, Port.highlightTypst (requestId next) source )


requestId : Field -> String
requestId field =
    field.id ++ "#" ++ String.fromInt field.seq


type Msg
    = GotTree String Decode.Value
    | HandlePressed Float
    | HandleDragged Float
    | HandleReleased
    | Scrolled Float


update : Msg -> Field -> Field
update msg field =
    case msg of
        GotTree incoming value ->
            if incoming == requestId field then
                { field | tree = Decode.decodeValue Highlight.decoder value |> Result.toMaybe }

            else
                field

        HandlePressed clientY ->
            { field | drag = Just { startY = clientY, startHeight = field.height } }

        HandleDragged clientY ->
            case field.drag of
                Just drag ->
                    { field | height = clamp minHeight maxHeight (drag.startHeight + (clientY - drag.startY)) }

                Nothing ->
                    field

        HandleReleased ->
            { field | drag = Nothing }

        Scrolled scrollTop ->
            { field | scrollTop = scrollTop }


subscriptions : Field -> Sub Msg
subscriptions field =
    Sub.batch
        [ Port.typstHighlighted GotTree
        , case field.drag of
            Just _ ->
                Sub.batch
                    [ Browser.Events.onMouseMove (Decode.map HandleDragged (Decode.field "clientY" Decode.float))
                    , Browser.Events.onMouseUp (Decode.succeed HandleReleased)
                    ]

            Nothing ->
                Sub.none
        ]


view : (Msg -> msg) -> String -> String -> List (Attribute msg) -> Field -> Html msg
view toMsg hint source attributes field =
    div
        [ class "note-editor-field-wrap"
        , style "height" (String.fromFloat field.height ++ "px")
        ]
        [ div [ class "note-editor-highlight" ]
            [ div
                [ class "note-editor-highlight-scroll"
                , style "transform" ("translateY(-" ++ String.fromFloat field.scrollTop ++ "px)")
                ]
                [ case field.tree of
                    Just tree ->
                        Highlight.view tree

                    Nothing ->
                        text source
                ]
            ]
        , textarea
            ([ id field.id
             , class "note-editor-field"
             , placeholder hint
             , value source
             , attribute "autocorrect" "off"
             , attribute "autocapitalize" "off"
             , spellcheck False
             , on "scroll" (Decode.map (Scrolled >> toMsg) (Decode.at [ "target", "scrollTop" ] Decode.float))
             ]
                ++ attributes
            )
            []
        , div
            [ class "note-editor-resize-handle"
            , preventDefaultOn "mousedown"
                (Decode.map (\clientY -> ( toMsg (HandlePressed clientY), True )) (Decode.field "clientY" Decode.float))
            ]
            []
        ]
