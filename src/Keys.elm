module Keys exposing (Action(..), Key, action, decoder)

import Deck.FSRS exposing (Rating(..))
import Json.Decode as Decode
import List.Extra
import Page exposing (Page)
import Pages.Add as Add
import Pages.Review as Review
import Zoom


type alias Key =
    { key : String
    , meta : Bool
    , isTextInput : Bool
    }


type Action
    = NoAction
    | Toggle Page
    | ToReview Review.Msg
    | ToAdd Add.Msg
    | Zoomed (Float -> Float)


decoder : Decode.Decoder Key
decoder =
    Decode.map4
        (\key metaKey ctrlKey tagName ->
            { key = key
            , meta = metaKey || ctrlKey
            , isTextInput = tagName == "INPUT" || tagName == "TEXTAREA"
            }
        )
        (Decode.field "key" Decode.string)
        (Decode.field "metaKey" Decode.bool)
        (Decode.field "ctrlKey" Decode.bool)
        (Decode.at [ "target", "tagName" ] Decode.string)


action : Page -> Bool -> Key -> Action
action page revealed event =
    if event.meta && (event.key == "=" || event.key == "+") then
        Zoomed Zoom.closer

    else if event.meta && event.key == "-" then
        Zoomed Zoom.further

    else if event.meta && event.key == "0" then
        Zoomed Zoom.reset

    else if event.isTextInput then
        NoAction

    else if event.meta then
        String.toInt event.key
            |> Maybe.andThen (\n -> List.Extra.getAt (n - 1) Page.toggleable)
            |> Maybe.map Toggle
            |> Maybe.withDefault NoAction

    else if event.key == "Escape" then
        Toggle Page.Review

    else if page == Page.Review then
        reviewKey revealed event.key

    else if page == Page.Add then
        addKey event.key

    else
        NoAction


addKey : String -> Action
addKey key =
    case key of
        "i" ->
            ToAdd Add.editFront

        "o" ->
            ToAdd Add.editBack

        _ ->
            NoAction


reviewKey : Bool -> String -> Action
reviewKey revealed key =
    let
        rate rating =
            if revealed then
                ToReview (Review.rate rating)

            else
                NoAction
    in
    case key of
        " " ->
            if revealed then
                ToReview (Review.rate Good)

            else
                ToReview Review.reveal

        "Enter" ->
            if revealed then
                NoAction

            else
                ToReview Review.reveal

        "1" ->
            rate Again

        "2" ->
            rate Hard

        "3" ->
            rate Good

        "4" ->
            rate Easy

        "i" ->
            ToReview Review.editFront

        "o" ->
            if revealed then
                ToReview Review.editBack

            else
                NoAction

        _ ->
            NoAction
