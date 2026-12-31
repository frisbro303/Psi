module Pages.Add exposing (Model, Msg, OutMsg(..), editBack, editFront, init, preambleChanged, subscriptions, themeChanged, update, view)

import Context exposing (Context)
import Dict exposing (Dict)
import Html exposing (Html, button, div, hr, p, text)
import Html.Attributes exposing (class, id)
import Html.Events exposing (onClick)
import Ops.Op as Op exposing (Change, OpKind(..))
import Typst.Editor as Editor


type alias Model =
    { front : Editor.Model
    , back : Editor.Model
    , preamble : String
    , knownImages : Dict String String
    , error : Maybe String
    }


init : Context -> Model
init context =
    fresh context.preamble context.images


fresh : String -> Dict String String -> Model
fresh preamble knownImages =
    { front = Editor.init "add-front" "Front" "i" True preamble knownImages
    , back = Editor.init "add-back" "Back" "o" True preamble knownImages
    , preamble = preamble
    , knownImages = knownImages
    , error = Nothing
    }


type Msg
    = FrontMsg Editor.Msg
    | BackMsg Editor.Msg
    | SubmitClicked
    | CancelClicked
    | ThemeChanged
    | PreambleChanged String


type OutMsg
    = NoOutMsg
    | Record Change
    | Submitted Change
    | Canceled


editFront : Msg
editFront =
    FrontMsg Editor.requestFocus


editBack : Msg
editBack =
    BackMsg Editor.requestFocus


themeChanged : Msg
themeChanged =
    ThemeChanged


preambleChanged : String -> Msg
preambleChanged =
    PreambleChanged


update : Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update msg model =
    case msg of
        FrontMsg frontMsg ->
            let
                ( frontModel, cmd, outMsg ) =
                    Editor.update frontMsg model.front

                modelAfterFront =
                    { model | front = frontModel }
            in
            case outMsg of
                Editor.ImageAdded imgId data ->
                    ( modelAfterFront, Cmd.map FrontMsg cmd, Record (always (AddImage { id = imgId, data = data })) )

                Editor.ShiftEnterChain ->
                    let
                        ( modelAfterChain, chainCmd, _ ) =
                            update editBack modelAfterFront
                    in
                    ( modelAfterChain, Cmd.batch [ Cmd.map FrontMsg cmd, chainCmd ], NoOutMsg )

                _ ->
                    ( modelAfterFront, Cmd.map FrontMsg cmd, NoOutMsg )

        BackMsg backMsg ->
            let
                ( backModel, cmd, outMsg ) =
                    Editor.update backMsg model.back

                modelAfterBack =
                    { model | back = backModel }
            in
            case outMsg of
                Editor.ImageAdded imgId data ->
                    ( modelAfterBack, Cmd.map BackMsg cmd, Record (always (AddImage { id = imgId, data = data })) )

                Editor.ShiftEnterChain ->
                    let
                        ( modelAfterSubmit, submitCmd, submitOut ) =
                            update SubmitClicked modelAfterBack
                    in
                    ( modelAfterSubmit, Cmd.batch [ Cmd.map BackMsg cmd, submitCmd ], submitOut )

                _ ->
                    ( modelAfterBack, Cmd.map BackMsg cmd, NoOutMsg )

        SubmitClicked ->
            if Editor.isBlank model.front || Editor.isBlank model.back then
                ( { model | error = Just "Both sides are required" }, Cmd.none, NoOutMsg )

            else
                let
                    ( front, back ) =
                        ( Editor.currentSource model.front, Editor.currentSource model.back )
                in
                ( fresh model.preamble model.knownImages
                , Cmd.none
                , Submitted (\now -> CreateCard { id = Op.newCardId now, front = front, back = back, source = Nothing })
                )

        CancelClicked ->
            ( fresh model.preamble model.knownImages, Cmd.none, Canceled )

        ThemeChanged ->
            updateBothEditors Editor.recompile model

        PreambleChanged preamble ->
            updateBothEditors (Editor.preambleChanged preamble) { model | preamble = preamble }


updateBothEditors : Editor.Msg -> Model -> ( Model, Cmd Msg, OutMsg )
updateBothEditors editorMsg model =
    let
        ( frontModel, frontCmd, _ ) =
            Editor.update editorMsg model.front

        ( backModel, backCmd, _ ) =
            Editor.update editorMsg model.back
    in
    ( { model | front = frontModel, back = backModel }
    , Cmd.batch [ Cmd.map FrontMsg frontCmd, Cmd.map BackMsg backCmd ]
    , NoOutMsg
    )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Sub.map FrontMsg (Editor.subscriptions model.front)
        , Sub.map BackMsg (Editor.subscriptions model.back)
        ]


view : Model -> Html Msg
view model =
    div [ class "review-card-area" ]
        [ Html.map FrontMsg (Editor.view model.front)
        , hr [ class "review-divider" ] []
        , Html.map BackMsg (Editor.view model.back)
        , case model.error of
            Just err ->
                p [ class "note-editor-error" ] [ text err ]

            Nothing ->
                text ""
        , div [ class "review-actions" ]
            [ button [ id "add-submit-button", class "button-primary", onClick SubmitClicked ] [ text "Add" ]
            , button [ class "button-ghost", onClick CancelClicked ] [ text "Cancel" ]
            ]
        ]
