module Drafts exposing (Model, Msg, OutMsg(..), init, pdfDropped, preambleChanged, split, subscriptions, themeChanged, update, view)

import Ai
import Browser.Events
import Deck.Card as Card exposing (CardId)
import Dict exposing (Dict)
import Html exposing (Html, button, div, h3, hr, p, span, text, textarea)
import Html.Attributes exposing (class, disabled, placeholder, style, value)
import Html.Events exposing (onClick, onInput, preventDefaultOn)
import Json.Decode as Decode
import Ops.Op exposing (Change, OpKind(..))
import Set exposing (Set)
import Typst.Editor as Editor
import UUID


type alias Model =
    { status : Ai.ModelStatus
    , note : String
    , noteHeight : Float
    , noteDrag : Maybe { startY : Float, startHeight : Float }
    , job : Maybe Job
    , shown : List Proposal
    , resolved : Int
    , waiting : List Pending
    , nextKey : Int
    , splitting : Maybe Origin
    , splitAccepted : Set String
    , error : Maybe String
    , preamble : String
    , images : Dict String String
    }


type Job
    = Drafting
    | Splitting
    | Reading { name : String, page : Int, pages : Int, failed : Int }


type alias Origin =
    { id : CardId
    , source : Maybe Card.Source
    }


type alias Pending =
    { front : String
    , back : String
    , source : Maybe Card.Source
    , origin : Maybe CardId
    }


type alias Proposal =
    { key : Int
    , front : Editor.Model
    , back : Editor.Model
    , source : Maybe Card.Source
    , origin : Maybe CardId
    }


shownAtOnce : Int
shownAtOnce =
    1


init : String -> Dict String String -> Model
init preamble images =
    { status = Ai.Unknown
    , note = ""
    , noteHeight = 96
    , noteDrag = Nothing
    , job = Nothing
    , shown = []
    , resolved = 0
    , waiting = []
    , nextKey = 0
    , splitting = Nothing
    , splitAccepted = Set.empty
    , error = Nothing
    , preamble = preamble
    , images = images
    }


type Msg
    = StatusChanged Ai.ModelStatus
    | NoteChanged String
    | NoteHandlePressed Float
    | NoteHandleDragged Float
    | NoteHandleReleased
    | DraftClicked
    | Drafted Ai.Streamed
    | PageDrafted Ai.PageDrafted
    | PdfDropped String
    | StopClicked
    | RetryDownloadClicked
    | AcceptClicked Int
    | DiscardClicked Int
    | FrontMsg Int Editor.Msg
    | BackMsg Int Editor.Msg
    | ThemeChanged
    | PreambleChanged String


type OutMsg
    = Records (List Change)


themeChanged : Msg
themeChanged =
    ThemeChanged


preambleChanged : String -> Msg
preambleChanged =
    PreambleChanged


pdfDropped : String -> Msg
pdfDropped =
    PdfDropped


split : { id : CardId, front : String, back : String, source : Maybe Card.Source } -> Model -> ( Model, Cmd Msg )
split card model =
    if model.job /= Nothing then
        ( { model | error = Just "Wait for the current drafting to finish, or stop it." }, Cmd.none )

    else
        ( { model | resolved = freshCount model, job = Just Splitting, splitting = Just { id = card.id, source = card.source }, error = Nothing }
        , Ai.split model.preamble card
        )


update : Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update msg model =
    case msg of
        StatusChanged status ->
            ( { model | status = status }, Cmd.none, Records [] )

        NoteChanged note ->
            ( { model | note = note }, Cmd.none, Records [] )

        NoteHandlePressed clientY ->
            ( { model | noteDrag = Just { startY = clientY, startHeight = model.noteHeight } }, Cmd.none, Records [] )

        NoteHandleDragged clientY ->
            case model.noteDrag of
                Just drag ->
                    ( { model | noteHeight = clamp 64 480 (drag.startHeight + (clientY - drag.startY)) }, Cmd.none, Records [] )

                Nothing ->
                    ( model, Cmd.none, Records [] )

        NoteHandleReleased ->
            ( { model | noteDrag = Nothing }, Cmd.none, Records [] )

        DraftClicked ->
            if model.job /= Nothing || String.trim model.note == "" then
                ( model, Cmd.none, Records [] )

            else
                ( { model | resolved = freshCount model, job = Just Drafting, error = Nothing }, Ai.draft model.preamble model.note, Records [] )

        Drafted (Ai.Card d) ->
            let
                origin =
                    if model.job == Just Splitting then
                        model.splitting

                    else
                        Nothing
            in
            fill model
                [ { front = d.front
                  , back = d.back
                  , source = Maybe.andThen .source origin
                  , origin = Maybe.map .id origin
                  }
                ]
                |> noRecords

        Drafted (Ai.Finished error) ->
            let
                finished =
                    { model
                        | job = Nothing
                        , splitting = Nothing
                        , error = error
                        , note =
                            if model.job == Just Drafting && error == Nothing then
                                ""

                            else
                                model.note
                    }

                ( settled, deletions ) =
                    settleSplits [] (List.filterMap (Maybe.map .id) [ model.splitting ]) finished
            in
            ( settled, Cmd.none, Records deletions )

        PdfDropped path ->
            if model.job /= Nothing then
                ( { model | error = Just "Wait for the current drafting to finish, or stop it." }, Cmd.none, Records [] )

            else
                ( { model | resolved = freshCount model, job = Just (Reading { name = fileName path, page = 0, pages = 0, failed = 0 }), error = Nothing }
                , Ai.readPdf model.preamble path
                , Records []
                )

        PageDrafted page ->
            let
                failed =
                    case model.job of
                        Just (Reading reading) ->
                            reading.failed
                                + (if page.error /= Nothing && not page.done then
                                    1

                                   else
                                    0
                                  )

                        _ ->
                            0

                job =
                    if page.done then
                        Nothing

                    else
                        Just (Reading { name = fileName page.path, page = page.page, pages = page.pages, failed = failed })

                error =
                    if page.done then
                        case page.error of
                            Just message ->
                                Just message

                            Nothing ->
                                if failed > 0 then
                                    Just (String.fromInt failed ++ " pages couldn't be drafted.")

                                else
                                    Nothing

                    else
                        model.error
            in
            fill { model | job = job, error = error }
                (List.map
                    (\d ->
                        { front = d.front
                        , back = d.back
                        , source = Just { path = page.path, hash = page.hash, page = page.page, quote = d.quote }
                        , origin = Nothing
                        }
                    )
                    page.cards
                )
                |> noRecords

        StopClicked ->
            ( model, Ai.cancel, Records [] )

        RetryDownloadClicked ->
            ( model, Ai.retryDownload, Records [] )

        AcceptClicked key ->
            resolve True key model

        DiscardClicked key ->
            resolve False key model

        FrontMsg key editorMsg ->
            onEditor key editorMsg .front (\proposal editor -> { proposal | front = editor }) FrontMsg model

        BackMsg key editorMsg ->
            onEditor key editorMsg .back (\proposal editor -> { proposal | back = editor }) BackMsg model

        ThemeChanged ->
            allEditors Editor.recompile model

        PreambleChanged preamble ->
            allEditors (Editor.preambleChanged preamble) { model | preamble = preamble }


freshCount : Model -> Int
freshCount model =
    if List.isEmpty model.shown && List.isEmpty model.waiting then
        0

    else
        model.resolved


noRecords : ( Model, Cmd Msg ) -> ( Model, Cmd Msg, OutMsg )
noRecords ( model, cmd ) =
    ( model, cmd, Records [] )


fileName : String -> String
fileName path =
    path |> String.split "/" |> List.reverse |> List.head |> Maybe.withDefault path


pending : Proposal -> Pending
pending proposal =
    { front = Editor.currentSource proposal.front
    , back = Editor.currentSource proposal.back
    , source = proposal.source
    , origin = proposal.origin
    }


create : Pending -> Change
create card stamp =
    CreateCard { id = stamp.cardId, front = card.front, back = card.back, source = card.source }


fill : Model -> List Pending -> ( Model, Cmd Msg )
fill model incoming =
    let
        waiting =
            model.waiting ++ incoming

        room =
            shownAtOnce - List.length model.shown

        ( toShow, stillWaiting ) =
            ( List.take room waiting, List.drop room waiting )

        ( proposals, cmds, nextKey ) =
            List.foldl
                (\card ( built, commands, key ) ->
                    let
                        ( front, frontCmd ) =
                            Editor.initWithSource ("draft-" ++ String.fromInt key ++ "-front") "Front" "" False model.preamble model.images card.front

                        ( back, backCmd ) =
                            Editor.initWithSource ("draft-" ++ String.fromInt key ++ "-back") "Back" "" False model.preamble model.images card.back
                    in
                    ( built ++ [ { key = key, front = front, back = back, source = card.source, origin = card.origin } ]
                    , commands ++ [ Cmd.map (FrontMsg key) frontCmd, Cmd.map (BackMsg key) backCmd ]
                    , key + 1
                    )
                )
                ( [], [], model.nextKey )
                toShow
    in
    ( { model | shown = model.shown ++ proposals, waiting = stillWaiting, nextKey = nextKey }, Cmd.batch cmds )


resolve : Bool -> Int -> Model -> ( Model, Cmd Msg, OutMsg )
resolve accept key model =
    case List.filter (\proposal -> proposal.key == key) model.shown |> List.head of
        Nothing ->
            ( model, Cmd.none, Records [] )

        Just proposal ->
            let
                card =
                    pending proposal

                accepted =
                    if accept then
                        List.filterMap identity [ card.origin ]

                    else
                        []

                ( afterSplits, deletions ) =
                    settleSplits accepted (List.filterMap identity [ card.origin ]) { model | shown = List.filter (\p -> p.key /= key) model.shown, resolved = model.resolved + 1 }

                ( filled, cmd ) =
                    fill afterSplits []
            in
            ( filled
            , cmd
            , Records
                ((if accept then
                    [ create card ]

                  else
                    []
                 )
                    ++ deletions
                )
            )


settleSplits : List CardId -> List CardId -> Model -> ( Model, List Change )
settleSplits accepted touched model =
    let
        acceptedNow =
            List.foldl (\id set -> Set.insert (UUID.toString id) set) model.splitAccepted accepted

        stillOpen id =
            List.any (\p -> p.origin == Just id) model.shown
                || List.any (\p -> p.origin == Just id) model.waiting
                || Maybe.map .id model.splitting
                == Just id

        candidates =
            touched ++ accepted ++ List.filterMap (\key -> UUID.fromString key |> Result.toMaybe) (Set.toList acceptedNow)

        finished =
            candidates
                |> List.filter (\id -> Set.member (UUID.toString id) acceptedNow && not (stillOpen id))
                |> List.foldl
                    (\id acc ->
                        if List.member id acc then
                            acc

                        else
                            acc ++ [ id ]
                    )
                    []
    in
    ( { model | splitAccepted = List.foldl (\id set -> Set.remove (UUID.toString id) set) acceptedNow finished }
    , List.map (\id -> always (DeleteCard id)) finished
    )


onEditor : Int -> Editor.Msg -> (Proposal -> Editor.Model) -> (Proposal -> Editor.Model -> Proposal) -> (Int -> Editor.Msg -> Msg) -> Model -> ( Model, Cmd Msg, OutMsg )
onEditor key editorMsg get set wrap model =
    let
        step proposal ( shown, cmds, records ) =
            if proposal.key == key then
                let
                    ( editor, cmd, out ) =
                        Editor.update editorMsg (get proposal)
                in
                ( shown ++ [ set proposal editor ]
                , Cmd.map (wrap key) cmd :: cmds
                , case out of
                    Editor.ImageAdded imageId data ->
                        records ++ [ always (AddImage { id = imageId, data = data }) ]

                    _ ->
                        records
                )

            else
                ( shown ++ [ proposal ], cmds, records )

        ( newShown, newCmds, newRecords ) =
            List.foldl step ( [], [], [] ) model.shown
    in
    ( { model | shown = newShown }, Cmd.batch newCmds, Records newRecords )


allEditors : Editor.Msg -> Model -> ( Model, Cmd Msg, OutMsg )
allEditors editorMsg model =
    let
        step proposal ( shown, cmds ) =
            let
                ( front, frontCmd, _ ) =
                    Editor.update editorMsg proposal.front

                ( back, backCmd, _ ) =
                    Editor.update editorMsg proposal.back
            in
            ( shown ++ [ { proposal | front = front, back = back } ]
            , cmds ++ [ Cmd.map (FrontMsg proposal.key) frontCmd, Cmd.map (BackMsg proposal.key) backCmd ]
            )

        ( newShown, newCmds ) =
            List.foldl step ( [], [] ) model.shown
    in
    ( { model | shown = newShown }, Cmd.batch newCmds, Records [] )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        (Ai.modelChanged StatusChanged
            :: (case model.noteDrag of
                    Just _ ->
                        Sub.batch
                            [ Browser.Events.onMouseMove (Decode.map NoteHandleDragged (Decode.field "clientY" Decode.float))
                            , Browser.Events.onMouseUp (Decode.succeed NoteHandleReleased)
                            ]

                    Nothing ->
                        Sub.none
               )
            :: Ai.drafted Drafted
            :: Ai.pageDrafted PageDrafted
            :: List.concatMap
                (\proposal ->
                    [ Sub.map (FrontMsg proposal.key) (Editor.subscriptions proposal.front)
                    , Sub.map (BackMsg proposal.key) (Editor.subscriptions proposal.back)
                    ]
                )
                model.shown
        )


view : Model -> Html Msg
view model =
    div [ class "review-card-area drafts" ]
        ([ h3 [ class "drafts-heading" ] [ text "Draft with AI" ]
         , statusView model.status
         , if composing model then
            div [ class "drafts-compose" ]
                [ div [ class "drafts-note-wrap", style "height" (String.fromFloat model.noteHeight ++ "px") ]
                    [ textarea
                        [ class "drafts-note"
                        , placeholder "Paste a passage or write a rough note, or drop a PDF here."
                        , value model.note
                        , onInput NoteChanged
                        ]
                        []
                    , div
                        [ class "note-editor-resize-handle"
                        , preventDefaultOn "mousedown"
                            (Decode.map (\clientY -> ( NoteHandlePressed clientY, True )) (Decode.field "clientY" Decode.float))
                        ]
                        []
                    ]
                , div [ class "review-actions" ]
                    [ button
                        [ class "button-primary"
                        , onClick DraftClicked
                        , disabled (model.status /= Ai.Ready || String.trim model.note == "")
                        ]
                        [ text "Draft cards" ]
                    ]
                ]

           else
            div [ class "review-actions" ] (jobView model.job)
         , case model.error of
            Just error ->
                p [ class "note-editor-error" ] [ text error ]

            Nothing ->
                text ""
         ]
            ++ proposalsView model
        )


composing : Model -> Bool
composing model =
    model.job == Nothing && List.isEmpty model.shown && List.isEmpty model.waiting


statusView : Ai.ModelStatus -> Html Msg
statusView status =
    case status of
        Ai.Downloading received total ->
            p [ class "drafts-status" ]
                [ text
                    ("Downloading the AI model: "
                        ++ (if total > 0 then
                                String.fromInt (received * 100 // total) ++ "% of " ++ gigabytes total

                            else
                                gigabytes received
                           )
                    )
                ]

        Ai.Failed error ->
            p [ class "drafts-status" ]
                [ span [ class "note-editor-error" ] [ text error ]
                , button [ class "button-ghost", onClick RetryDownloadClicked ] [ text "Try again" ]
                ]

        Ai.Missing ->
            p [ class "drafts-status" ]
                [ text "The AI model isn't downloaded."
                , button [ class "button-ghost", onClick RetryDownloadClicked ] [ text "Download (2.5 GB)" ]
                ]

        _ ->
            text ""


gigabytes : Int -> String
gigabytes bytes =
    String.fromFloat (toFloat (round (toFloat bytes / 1.0e8)) / 10) ++ " GB"


jobView : Maybe Job -> List (Html Msg)
jobView job =
    case job of
        Nothing ->
            []

        Just Drafting ->
            [ span [ class "drafts-status" ] [ text "Drafting…" ], button [ class "button-ghost", onClick StopClicked ] [ text "Stop" ] ]

        Just Splitting ->
            [ span [ class "drafts-status" ] [ text "Splitting…" ], button [ class "button-ghost", onClick StopClicked ] [ text "Stop" ] ]

        Just (Reading reading) ->
            [ span [ class "drafts-status" ]
                [ text
                    (if reading.pages == 0 then
                        "Reading " ++ reading.name ++ "…"

                     else
                        reading.name ++ ": page " ++ String.fromInt reading.page ++ " of " ++ String.fromInt reading.pages
                    )
                ]
            , button [ class "button-ghost", onClick StopClicked ] [ text "Stop" ]
            ]


proposalsView : Model -> List (Html Msg)
proposalsView model =
    let
        total =
            model.resolved + List.length model.shown + List.length model.waiting

        counter =
            "Card "
                ++ String.fromInt (model.resolved + 1)
                ++ " of "
                ++ String.fromInt total
                ++ (if model.job == Nothing then
                        ""

                    else
                        " so far"
                   )
    in
    List.map (proposalView counter) model.shown


proposalView : String -> Proposal -> Html Msg
proposalView counter proposal =
    div [ class "draft-proposal" ]
        [ p [ class "drafts-counter" ] [ text counter ]
        , Html.map (FrontMsg proposal.key) (Editor.view proposal.front)
        , hr [ class "review-divider" ] []
        , Html.map (BackMsg proposal.key) (Editor.view proposal.back)
        , case proposal.source of
            Just source ->
                p [ class "review-source" ] [ text (Card.sourceLabel source) ]

            Nothing ->
                text ""
        , div [ class "review-actions" ]
            [ button [ class "button-primary", onClick (AcceptClicked proposal.key) ] [ text "Add" ]
            , button [ class "button-ghost", onClick (DiscardClicked proposal.key) ] [ text "Discard" ]
            ]
        ]
