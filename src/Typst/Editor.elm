module Typst.Editor exposing (Model, Msg, OutMsg(..), currentSource, init, initWithSource, isBlank, preambleChanged, recompile, requestFocus, subscriptions, update, view)

import Browser.Events
import Dict exposing (Dict)
import Html exposing (Html, div, img, span, text)
import Html.Attributes exposing (class, classList, id, src)
import Html.Events exposing (on, onClick, onFocus, onInput)
import Json.Decode as Decode
import Random
import Task
import Time
import Typst.Editor.Images as Images
import Typst.Editor.OutsideClick as OutsideClick
import Typst.Field as Field exposing (Field)
import Typst.Keymap as Keymap
import Typst.Port as Port
import UUID
import Url


type alias Model =
    { id : String
    , fieldPlaceholder : String
    , shortcutHint : String
    , preamble : String
    , chainable : Bool
    , committedSource : String
    , committedResult : Result String String
    , draftSource : String
    , draftResult : Result String String
    , manualEditing : Bool
    , pendingRefocus : Bool
    , field : Field
    , knownImages : Dict String String
    , pendingImages : Dict String String
    , requestSeq : Int
    , imageError : Maybe String
    }


init : String -> String -> String -> Bool -> String -> Dict String String -> Model
init id fieldPlaceholder shortcutHint chainable preamble knownImages =
    { id = id
    , fieldPlaceholder = fieldPlaceholder
    , shortcutHint = shortcutHint
    , preamble = preamble
    , chainable = chainable
    , committedSource = ""
    , committedResult = Err ""
    , draftSource = ""
    , draftResult = Err ""
    , manualEditing = False
    , pendingRefocus = False
    , field = Field.init ("editable-typst-" ++ id) 96
    , knownImages = knownImages
    , pendingImages = Dict.empty
    , requestSeq = 0
    , imageError = Nothing
    }


initWithSource : String -> String -> String -> Bool -> String -> Dict String String -> String -> ( Model, Cmd Msg )
initWithSource id fieldPlaceholder shortcutHint chainable preamble knownImages existingSource =
    let
        empty =
            init id fieldPlaceholder shortcutHint chainable preamble knownImages

        model =
            { empty | committedSource = existingSource, draftSource = existingSource }
    in
    if String.trim existingSource == "" then
        ( model, Cmd.none )

    else
        let
            ( field, highlightCmd ) =
                Field.highlight existingSource model.field
        in
        ( { model | field = field }
        , Cmd.batch
            [ Port.compileTypst (requestId id 0) preamble existingSource (Images.attachments knownImages Dict.empty existingSource)
            , highlightCmd
            ]
        )


requestId : String -> Int -> String
requestId id seq =
    id ++ "#" ++ String.fromInt seq


findImageId : String -> Dict String String -> Maybe String
findImageId data images =
    Dict.toList images
        |> List.filter (\( _, v ) -> v == data)
        |> List.head
        |> Maybe.map Tuple.first


isEditing : Model -> Bool
isEditing model =
    model.manualEditing || isBlank model


isBlank : Model -> Bool
isBlank model =
    String.trim (currentSource model) == ""


currentSource : Model -> String
currentSource model =
    if model.manualEditing then
        model.draftSource

    else
        model.committedSource


type Msg
    = EditStarted
    | FocusRequested
    | DraftChanged String
    | ImageDataReceived { data : String, start : Int, end : Int }
    | ImageErrorReceived String
    | GotTimeForImageInsert { data : String, start : Int, end : Int } Time.Posix
    | GotDraftResult String (Result String String)
    | Committed
    | NativeBlurred Bool
    | WindowFocusChanged Bool
    | OutsideClicked
    | FieldMsg Field.Msg
    | Recompile
    | PreambleChanged String
    | KeyOutcome Keymap.Outcome


requestFocus : Msg
requestFocus =
    FocusRequested


preambleChanged : String -> Msg
preambleChanged =
    PreambleChanged


recompile : Msg
recompile =
    Recompile


type OutMsg
    = NoOutMsg
    | SourceCommitted String
    | ImageAdded String String
    | ShiftEnterChain


update : Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update msg model =
    case msg of
        EditStarted ->
            if isEditing model then
                ( model, Cmd.none, NoOutMsg )

            else
                ( { model
                    | manualEditing = True
                    , draftSource = model.committedSource
                    , draftResult = model.committedResult
                  }
                , Port.focusField (textareaId model)
                , NoOutMsg
                )

        FocusRequested ->
            ( if model.manualEditing then
                model

              else
                { model
                    | manualEditing = True
                    , draftSource = model.committedSource
                    , draftResult = model.committedResult
                }
            , Port.focusField (textareaId model)
            , NoOutMsg
            )

        DraftChanged newSource ->
            let
                newModel =
                    { model | draftSource = newSource, requestSeq = model.requestSeq + 1, imageError = Nothing }

                reqId =
                    requestId newModel.id newModel.requestSeq

                ( field, highlightCmd ) =
                    Field.highlight newSource newModel.field
            in
            ( { newModel | field = field }
            , Cmd.batch
                [ Port.compileTypst reqId newModel.preamble newSource (Images.attachments newModel.knownImages newModel.pendingImages newSource)
                , highlightCmd
                ]
            , NoOutMsg
            )

        ImageDataReceived imageData ->
            if Images.isTooLarge imageData.data then
                ( { model | imageError = Just "That image is too large to add to a card (limit ~1.5MB). Try a smaller image or a screenshot of just the relevant part." }
                , Cmd.none
                , NoOutMsg
                )

            else
                ( { model | imageError = Nothing }, Task.perform (GotTimeForImageInsert imageData) Time.now, NoOutMsg )

        ImageErrorReceived message ->
            ( { model | imageError = Just message }, Cmd.none, NoOutMsg )

        GotTimeForImageInsert { data, start, end } now ->
            let
                existingId =
                    findImageId data (Dict.union model.pendingImages model.knownImages)

                imgId =
                    case existingId of
                        Just id ->
                            id

                        Nothing ->
                            Random.step UUID.generator (Random.initialSeed (Time.posixToMillis now))
                                |> Tuple.first
                                |> UUID.toString

                reference =
                    "#image(\"" ++ imgId ++ ".png\", width: 100%)"

                newValue =
                    String.left start model.draftSource ++ reference ++ String.dropLeft end model.draftSource

                newPos =
                    start + String.length reference

                newModel =
                    { model
                        | draftSource = newValue
                        , pendingImages =
                            case existingId of
                                Just _ ->
                                    model.pendingImages

                                Nothing ->
                                    Dict.insert imgId data model.pendingImages
                        , requestSeq = model.requestSeq + 1
                    }

                reqId =
                    requestId newModel.id newModel.requestSeq

                ( field, highlightCmd ) =
                    Field.highlight newValue newModel.field
            in
            ( { newModel | field = field }
            , Cmd.batch
                [ Port.compileTypst reqId newModel.preamble newValue (Images.attachments newModel.knownImages newModel.pendingImages newValue)
                , highlightCmd
                , Port.setSelection (textareaId newModel) newPos newPos
                ]
            , case existingId of
                Just _ ->
                    NoOutMsg

                Nothing ->
                    ImageAdded imgId data
            )

        GotDraftResult incomingRequestId result ->
            if incomingRequestId /= requestId model.id model.requestSeq then
                ( model, Cmd.none, NoOutMsg )

            else if isEditing model then
                ( { model | draftResult = result }, Cmd.none, NoOutMsg )

            else
                ( { model | committedResult = result }, Cmd.none, NoOutMsg )

        Committed ->
            let
                changed =
                    model.draftSource /= model.committedSource
            in
            ( { model
                | manualEditing = False
                , committedSource = model.draftSource
                , committedResult = model.draftResult
              }
            , Cmd.none
            , if changed then
                SourceCommitted model.draftSource

              else
                NoOutMsg
            )

        NativeBlurred windowHasFocus ->
            if windowHasFocus then
                update Committed model

            else
                ( { model | pendingRefocus = True }, Cmd.none, NoOutMsg )

        WindowFocusChanged hasFocus ->
            if hasFocus && model.pendingRefocus then
                ( { model | pendingRefocus = False }, Port.focusField (textareaId model), NoOutMsg )

            else
                ( model, Cmd.none, NoOutMsg )

        OutsideClicked ->
            let
                ( committedModel, _, outMsg ) =
                    update Committed model
            in
            ( committedModel, Port.blurField (textareaId model), outMsg )

        FieldMsg fieldMsg ->
            ( { model | field = Field.update fieldMsg model.field }, Cmd.none, NoOutMsg )

        Recompile ->
            let
                source =
                    currentSource model
            in
            if String.trim source == "" then
                ( model, Cmd.none, NoOutMsg )

            else
                let
                    newModel =
                        { model | requestSeq = model.requestSeq + 1 }
                in
                ( newModel
                , Port.compileTypst (requestId newModel.id newModel.requestSeq) newModel.preamble source (Images.attachments newModel.knownImages newModel.pendingImages source)
                , NoOutMsg
                )

        PreambleChanged preamble ->
            update Recompile { model | preamble = preamble }

        KeyOutcome outcome ->
            case outcome of
                Keymap.PassThrough ->
                    ( model, Cmd.none, NoOutMsg )

                Keymap.Blur ->
                    ( model, Port.blurField (textareaId model), NoOutMsg )

                Keymap.Chain ->
                    ( model, Cmd.none, ShiftEnterChain )

                Keymap.Replace edit ->
                    ( model, Port.applyEdit (textareaId model) edit, NoOutMsg )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Port.typstCompiled GotDraftResult
        , Sub.map FieldMsg (Field.subscriptions model.field)
        , Port.windowFocusChanged WindowFocusChanged
        , if model.manualEditing then
            Browser.Events.onMouseDown (OutsideClick.decoder (boxId model) OutsideClicked)

          else
            Sub.none
        ]


boxId : Model -> String
boxId model =
    "review-box-" ++ model.id


imageDataDecoder : Decode.Decoder Msg
imageDataDecoder =
    Decode.map3 (\data start end -> ImageDataReceived { data = data, start = start, end = end })
        (Decode.at [ "detail", "data" ] Decode.string)
        (Decode.at [ "target", "selectionStart" ] Decode.int)
        (Decode.at [ "target", "selectionEnd" ] Decode.int)


imageErrorDecoder : Decode.Decoder Msg
imageErrorDecoder =
    Decode.map ImageErrorReceived (Decode.at [ "detail", "message" ] Decode.string)


nativeBlurDecoder : Decode.Decoder Msg
nativeBlurDecoder =
    Decode.map NativeBlurred (Decode.at [ "detail", "windowHasFocus" ] Decode.bool)


view : Model -> Html Msg
view model =
    div
        [ id (boxId model)
        , class "review-box"
        , classList [ ( "review-box--editing", isEditing model ) ]
        , onClick EditStarted
        ]
        [ div [ class "editor-edit" ]
            (Field.view FieldMsg
                model.fieldPlaceholder
                model.draftSource
                [ onInput DraftChanged
                , on "typst-blur" nativeBlurDecoder
                , onFocus FocusRequested
                , on "typst-image-data" imageDataDecoder
                , on "typst-image-error" imageErrorDecoder
                , Keymap.onKeyDown model.chainable KeyOutcome
                ]
                model.field
                :: (if String.trim model.draftSource == "" then
                        []

                    else
                        [ div [ class "note-editor-preview" ] [ previewView model.draftResult ] ]
                   )
                ++ (case model.imageError of
                        Just message ->
                            [ div [ class "note-editor-error" ] [ text message ] ]

                        Nothing ->
                            []
                   )
            )
        , div [ class "editor-preview-layer" ]
            [ previewView model.committedResult
            , span [ class "editor-hint" ] [ text model.shortcutHint ]
            ]
        ]


previewView : Result String String -> Html msg
previewView result =
    case result of
        Ok svg ->
            img [ src (svgDataUrl svg) ] []

        Err error ->
            div [ class "note-editor-error" ] [ text error ]


svgDataUrl : String -> String
svgDataUrl svg =
    "data:image/svg+xml;charset=utf-8," ++ Url.percentEncode svg


textareaId : Model -> String
textareaId model =
    model.field.id
