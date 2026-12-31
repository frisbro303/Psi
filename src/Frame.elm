module Frame exposing (Status(..), pageBar, supportBar)

import Html exposing (Html, a, button, div, span, text)
import Html.Attributes exposing (attribute, class, classList, href, rel, target)
import Html.Events exposing (onClick)
import LucideIcons
import Page exposing (Page)
import Svg.Attributes exposing (height, width)


type Status
    = StatusHidden
    | StatusOk
    | StatusError String


pageBar : (Page -> msg) -> Page -> Status -> Html msg
pageBar toggled current account =
    div [ class "page-bar", attribute "data-tauri-drag-region" "true" ]
        (List.map (pageIcon toggled current account) Page.toggleable)


pageIcon : (Page -> msg) -> Page -> Status -> Page -> Html msg
pageIcon toggled current account page =
    let
        status =
            if page == Page.Account then
                account

            else
                StatusHidden
    in
    button
        [ class "page-icon"
        , classList [ ( "page-icon-active", current == page ) ]
        , onClick (toggled page)
        ]
        ([ Page.icon page
         , span [ class "tooltip" ] [ text (tooltip status page) ]
         ]
            ++ (case status of
                    StatusHidden ->
                        []

                    StatusOk ->
                        [ span [ class "page-icon-dot page-icon-dot--ok" ] [] ]

                    StatusError _ ->
                        [ span [ class "page-icon-dot page-icon-dot--error" ] [] ]
               )
        )


tooltip : Status -> Page -> String
tooltip status page =
    let
        label =
            case Page.shortcutLabel page of
                Just shortcut ->
                    Page.label page ++ " (" ++ shortcut ++ ")"

                Nothing ->
                    Page.label page
    in
    case status of
        StatusError message ->
            label ++ " — " ++ message

        _ ->
            label


supportBar : Html msg
supportBar =
    div [ class "settings-support-bar" ]
        [ a
            [ class "settings-support-link"
            , href "https://www.buymeacoffee.com/frisbro"
            , target "_blank"
            , rel "noopener noreferrer"
            ]
            [ LucideIcons.coffeeIcon [ width "16", height "16" ]
            , text "Buy Me a Coffee"
            ]
        ]
