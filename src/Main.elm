module Main exposing (main)

import Ai
import Browser
import Browser.Events
import Context exposing (Context)
import DeepLink
import Device exposing (Device)
import Drafts
import Frame
import Html exposing (Html, button, div, h3, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Json.Decode as Decode
import Json.Encode as Encode
import Keys
import Local.Data as Data
import Local.Db as Db
import Local.Store as Store
import Ops.Op as Op exposing (Change)
import Ops.OpsLog as OpsLog
import Page exposing (Page)
import Pages.Add as Add
import Pages.Review as Review
import Pages.Settings as Settings
import Pages.Stats as Stats
import Random
import Sync.AccountSettings as AccountSettings
import Sync.Auth as Auth
import Sync.LocalOps as LocalOps
import Sync.Session as Session exposing (Session, SessionUpdate(..))
import Sync.SessionLifecycle as SessionLifecycle
import Task
import Theme
import Time
import Typst.Port as Port
import Zoom


type alias Model =
    { auth : Auth.Model
    , accountSettings : AccountSettings.Model
    , session : Maybe Session
    , localOps : LocalOps.Model
    , device : Device
    , context : Context
    , add : Add.Model
    , drafts : Drafts.Model
    , review : Review.Model
    , stats : Stats.Model
    , settings : Settings.Model
    , page : Page
    , syncError : Maybe String
    , storageError : Maybe String
    , seed : Random.Seed
    }


type Msg
    = AuthMsg Auth.Msg
    | AccountSettingsMsg AccountSettings.Msg
    | StoreLoaded String Decode.Value
    | LocalOpsMsg LocalOps.Msg
    | AddMsg Add.Msg
    | DraftsMsg Drafts.Msg
    | PdfDropped String
    | ReviewMsg Review.Msg
    | StatsMsg Stats.Msg
    | SettingsMsg Settings.Msg
    | Stamped Change Time.Posix
    | PageToggled Page
    | KeyPressed Keys.Key
    | ExportDataClicked
    | ImportDataClicked
    | GotImportedJson String
    | Rerender
    | WindowFocused Bool
    | StorageFailed String
    | DeepLinked DeepLink.Link
    | StorageErrorDismissed


main : Program Int Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }


init : Int -> ( Model, Cmd Msg )
init entropy =
    let
        ( localOpsModel, localOpsCmd ) =
            LocalOps.init

        ( statsModel, statsCmd ) =
            Stats.init

        context =
            Context.fromLog Device.default (LocalOps.log localOpsModel)
    in
    ( { auth = Auth.init
      , accountSettings = AccountSettings.init
      , session = Nothing
      , localOps = localOpsModel
      , device = Device.default
      , context = context
      , add = Add.init context
      , drafts = Drafts.init context.preamble context.images
      , review = Review.init
      , stats = statsModel
      , settings = Settings.default
      , page = Page.Review
      , syncError = Nothing
      , storageError = Nothing
      , seed = Random.initialSeed entropy
      }
    , Cmd.batch
        [ Session.request
        , Theme.setTheme Device.default.theme
        , Device.request
        , Cmd.map LocalOpsMsg localOpsCmd
        , Cmd.map ReviewMsg Review.requestPick
        , Cmd.map StatsMsg statsCmd
        ]
    )


refresh : Model -> ( Model, Cmd Msg )
refresh model =
    let
        context =
            Context.fromLog model.device (LocalOps.log model.localOps)

        refreshed =
            { model | context = context }
    in
    if context.preamble == model.context.preamble then
        ( refreshed, Cmd.none )

    else
        toEditors (Add.preambleChanged context.preamble) (Review.preambleChanged context.preamble) (Drafts.preambleChanged context.preamble) refreshed


toEditors : Add.Msg -> Review.Msg -> Drafts.Msg -> Model -> ( Model, Cmd Msg )
toEditors addMsg reviewMsg draftsMsg model =
    let
        ( afterAdd, addCmd ) =
            updateAdd addMsg model

        ( afterReview, reviewCmd ) =
            updateReview reviewMsg afterAdd

        ( afterDrafts, draftsCmd ) =
            updateDrafts draftsMsg afterReview
    in
    ( afterDrafts, Cmd.batch [ addCmd, reviewCmd, draftsCmd ] )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        AuthMsg authMsg ->
            let
                ( authModel, cmd, sessionUpdate ) =
                    Auth.update authMsg model.auth

                ( updated, sessionCmd ) =
                    applySession sessionUpdate { model | auth = authModel }
            in
            ( updated, Cmd.batch [ Cmd.map AuthMsg cmd, sessionCmd ] )

        AccountSettingsMsg accountSettingsMsg ->
            let
                ( accountSettingsModel, cmd, sessionUpdate ) =
                    AccountSettings.update accountSettingsMsg model.accountSettings

                ( updated, sessionCmd ) =
                    applySession sessionUpdate { model | accountSettings = accountSettingsModel }
            in
            ( updated, Cmd.batch [ Cmd.map AccountSettingsMsg cmd, sessionCmd ] )

        StoreLoaded loadedKey value ->
            case ( Session.decodeFromStore loadedKey value, Device.decodeFromStore loadedKey value ) of
                ( Just session, _ ) ->
                    let
                        ( updated, sessionCmd ) =
                            applySession (SessionEstablished session) model
                    in
                    ( updated, Cmd.batch [ sessionCmd, Cmd.map AuthMsg (Auth.refresh session.refreshToken) ] )

                ( Nothing, Just device ) ->
                    let
                        ( refreshed, refreshCmd ) =
                            refresh { model | device = device }
                    in
                    ( refreshed, Cmd.batch [ Theme.setTheme device.theme, Zoom.set device.zoom, refreshCmd ] )

                ( Nothing, Nothing ) ->
                    ( model, Cmd.none )

        LocalOpsMsg localOpsMsg ->
            let
                ( localOpsModel, cmd, syncStatus ) =
                    LocalOps.update model.session localOpsMsg model.localOps
            in
            logChanged localOpsModel (Cmd.map LocalOpsMsg cmd) (withSyncStatus syncStatus model)

        AddMsg addMsg ->
            updateAdd addMsg model

        DraftsMsg draftsMsg ->
            updateDrafts draftsMsg model

        PdfDropped path ->
            if model.page == Page.Add then
                updateDrafts (Drafts.pdfDropped path) model

            else
                ( model, Cmd.none )

        ReviewMsg reviewMsg ->
            updateReview reviewMsg model

        StatsMsg statsMsg ->
            let
                ( statsModel, statsCmd ) =
                    Stats.update model.context statsMsg model.stats
            in
            ( { model | stats = statsModel }, Cmd.map StatsMsg statsCmd )

        SettingsMsg settingsMsg ->
            let
                ( settingsModel, settingsCmd, outMsg ) =
                    Settings.update settingsMsg model.settings

                ( updated, outCmd ) =
                    case outMsg of
                        Settings.NoOutMsg ->
                            ( model, Cmd.none )

                        Settings.Record change ->
                            ( model, record change )

                        Settings.ThemeChosen theme ->
                            let
                                device =
                                    model.device

                                themed =
                                    { device | theme = theme }
                            in
                            ( { model | device = themed }, Cmd.batch [ Theme.setTheme theme, Device.save themed ] )
            in
            ( { updated | settings = settingsModel }, Cmd.batch [ Cmd.map SettingsMsg settingsCmd, outCmd ] )

        Stamped change now ->
            let
                ( op, seed ) =
                    Op.stamp model.seed now change

                ( localOpsModel, cmd ) =
                    LocalOps.insertNewOp model.session op model.localOps
            in
            logChanged localOpsModel (Cmd.map LocalOpsMsg cmd) ( { model | seed = seed }, Cmd.none )

        PageToggled page ->
            togglePage page model

        KeyPressed key ->
            case Keys.action model.page (Review.isRevealed model.review) key of
                Keys.NoAction ->
                    ( model, Cmd.none )

                Keys.Toggle page ->
                    togglePage page model

                Keys.ToReview reviewMsg ->
                    updateReview reviewMsg model

                Keys.ToAdd addMsg ->
                    updateAdd addMsg model

                Keys.Zoomed change ->
                    let
                        device =
                            model.device

                        zoomed =
                            { device | zoom = change device.zoom }
                    in
                    if zoomed.zoom == device.zoom then
                        ( model, Cmd.none )

                    else
                        ( { model | device = zoomed }, Cmd.batch [ Device.save zoomed, Zoom.set zoomed.zoom ] )

        DeepLinked (DeepLink.SignedIn refreshToken) ->
            ( { model | page = Page.Account }, Cmd.map AuthMsg (Auth.refresh refreshToken) )

        DeepLinked (DeepLink.Failed message) ->
            ( { model | page = Page.Account, auth = Auth.linkFailed message model.auth }, Cmd.none )

        DeepLinked DeepLink.Unknown ->
            ( model, Cmd.none )

        StorageFailed message ->
            ( { model | storageError = Just message }, Cmd.none )

        StorageErrorDismissed ->
            ( { model | storageError = Nothing }, Cmd.none )

        WindowFocused focused ->
            ( model
            , if focused then
                Cmd.map LocalOpsMsg LocalOps.reload

              else
                Cmd.none
            )

        Rerender ->
            toEditors Add.themeChanged Review.themeChanged Drafts.themeChanged model

        ExportDataClicked ->
            ( model, Data.exportData (Encode.list Op.encoder (OpsLog.toList (LocalOps.log model.localOps))) )

        ImportDataClicked ->
            ( model, Data.requestImport )

        GotImportedJson raw ->
            case Decode.decodeString Op.listDecoder raw of
                Ok ops ->
                    let
                        ( localOpsModel, cmd, syncStatus ) =
                            LocalOps.update model.session (LocalOps.ImportedOps (OpsLog.fromList ops)) model.localOps
                    in
                    logChanged localOpsModel (Cmd.map LocalOpsMsg cmd) (withSyncStatus syncStatus model)

                Err _ ->
                    ( model, Cmd.none )


record : Change -> Cmd Msg
record change =
    Task.perform (Stamped change) Time.now


logChanged : LocalOps.Model -> Cmd Msg -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
logChanged localOpsModel cmd ( model, statusCmd ) =
    let
        ( refreshed, refreshCmd ) =
            refresh { model | localOps = localOpsModel }
    in
    ( refreshed, Cmd.batch [ cmd, statusCmd, refreshCmd, pickIfIdle refreshed.review ] )


applySession : SessionUpdate -> Model -> ( Model, Cmd Msg )
applySession sessionUpdate model =
    let
        ( updated, localOpsCmd ) =
            SessionLifecycle.apply sessionUpdate model
    in
    case sessionUpdate of
        SessionCleared ->
            let
                ( statsModel, statsCmd ) =
                    Stats.init

                ( refreshed, refreshCmd ) =
                    refresh { updated | review = Review.init, stats = statsModel }
            in
            ( refreshed
            , Cmd.batch
                [ Cmd.map LocalOpsMsg localOpsCmd
                , refreshCmd
                , Cmd.map ReviewMsg Review.requestPick
                , Cmd.map StatsMsg statsCmd
                ]
            )

        _ ->
            ( updated, Cmd.map LocalOpsMsg localOpsCmd )


withSyncStatus : LocalOps.SyncStatus -> Model -> ( Model, Cmd Msg )
withSyncStatus status model =
    case status of
        LocalOps.NoStatusChange ->
            ( model, Cmd.none )

        LocalOps.SyncFailed message ->
            ( { model | syncError = Just message }, Cmd.none )

        LocalOps.SessionExpired ->
            ( { model | syncError = Just "Reconnecting..." }
            , case model.session of
                Just session ->
                    Cmd.map AuthMsg (Auth.refresh session.refreshToken)

                Nothing ->
                    Cmd.none
            )

        LocalOps.SyncSucceeded ->
            ( { model | syncError = Nothing }, Cmd.none )


updateAdd : Add.Msg -> Model -> ( Model, Cmd Msg )
updateAdd addMsg model =
    let
        ( addModel, addCmd, outMsg ) =
            Add.update addMsg model.add

        ( updated, outCmd ) =
            case outMsg of
                Add.NoOutMsg ->
                    ( model, Cmd.none )

                Add.Record change ->
                    ( model, record change )

                Add.Submitted change ->
                    ( { model | page = Page.Review }, record change )

                Add.Canceled ->
                    ( { model | page = Page.Review }, pickIfIdle model.review )
    in
    ( { updated | add = addModel }, Cmd.batch [ Cmd.map AddMsg addCmd, outCmd ] )


updateDrafts : Drafts.Msg -> Model -> ( Model, Cmd Msg )
updateDrafts draftsMsg model =
    let
        ( draftsModel, draftsCmd, Drafts.Records changes ) =
            Drafts.update draftsMsg model.drafts
    in
    ( { model | drafts = draftsModel }, Cmd.batch (Cmd.map DraftsMsg draftsCmd :: List.map record changes) )


updateReview : Review.Msg -> Model -> ( Model, Cmd Msg )
updateReview reviewMsg model =
    let
        ( reviewModel, reviewCmd, outMsg ) =
            Review.update model.context reviewMsg model.review

        ( updated, outCmd ) =
            case outMsg of
                Review.NoOutMsg ->
                    ( model, Cmd.none )

                Review.Record change ->
                    ( model, record change )

                Review.AddRequested ->
                    ( { model | page = Page.Add }, Cmd.none )

                Review.LoginRequested ->
                    ( { model | page = Page.Account }, Cmd.none )

                Review.SplitRequested card ->
                    let
                        ( draftsModel, draftsCmd ) =
                            Drafts.split card model.drafts
                    in
                    ( { model | page = Page.Add, drafts = draftsModel }, Cmd.map DraftsMsg draftsCmd )
    in
    ( { updated | review = reviewModel }, Cmd.batch [ Cmd.map ReviewMsg reviewCmd, outCmd ] )


togglePage : Page -> Model -> ( Model, Cmd Msg )
togglePage page model =
    let
        newPage =
            if model.page == page then
                Page.Review

            else
                page

        ( left, leaveCmd ) =
            leave model.page { model | page = newPage }

        ( entered, enterCmd ) =
            enter newPage left
    in
    ( entered, Cmd.batch [ leaveCmd, enterCmd ] )


leave : Page -> Model -> ( Model, Cmd Msg )
leave page model =
    case page of
        Page.Add ->
            if model.page == Page.Review then
                ( { model | add = Add.init model.context }, Cmd.none )

            else
                ( model, Cmd.none )

        Page.Settings ->
            let
                draft =
                    Settings.preambleDraft model.settings

                device =
                    model.device
            in
            if draft == model.context.preamble then
                ( model, Cmd.none )

            else
                let
                    withDraft =
                        { device | preamble = Just draft }

                    ( refreshed, refreshCmd ) =
                        refresh { model | device = withDraft }
                in
                ( refreshed, Cmd.batch [ Device.save withDraft, refreshCmd ] )

        _ ->
            ( model, Cmd.none )


enter : Page -> Model -> ( Model, Cmd Msg )
enter page model =
    case page of
        Page.Review ->
            ( model, pickIfIdle model.review )

        Page.Stats ->
            ( model, Cmd.map StatsMsg Stats.requestSummary )

        Page.Account ->
            ( model, Cmd.map LocalOpsMsg (LocalOps.requestSync model.session model.localOps) )

        Page.Settings ->
            let
                ( settingsModel, settingsCmd ) =
                    Settings.open model.context model.device model.settings
            in
            ( { model | settings = settingsModel }, Cmd.map SettingsMsg settingsCmd )

        _ ->
            ( model, Cmd.none )


pickIfIdle : Review.Model -> Cmd Msg
pickIfIdle reviewModel =
    if Review.isIdle reviewModel then
        Cmd.map ReviewMsg Review.requestPick

    else
        Cmd.none


view : Model -> Html Msg
view model =
    div [ class "app" ]
        [ Frame.pageBar PageToggled model.page (accountStatus model)
        , case model.storageError of
            Just message ->
                div [ class "storage-error", onClick StorageErrorDismissed ]
                    [ text ("Couldn't save to disk: " ++ message ++ ". Recent changes may be lost when Psi closes.") ]

            Nothing ->
                text ""
        , div [ class "page-content" ] [ pageContent model ]
        , if model.page == Page.Settings then
            Frame.supportBar

          else
            text ""
        , if model.page == Page.Review then
            div [ class "review-fixed-bottom" ] [ Html.map ReviewMsg (Review.viewActions model.review) ]

          else
            text ""
        ]


accountStatus : Model -> Frame.Status
accountStatus model =
    case ( model.session, model.syncError ) of
        ( Nothing, _ ) ->
            Frame.StatusHidden

        ( Just _, Nothing ) ->
            Frame.StatusOk

        ( Just _, Just message ) ->
            Frame.StatusError message


pageContent : Model -> Html Msg
pageContent model =
    case model.page of
        Page.Review ->
            Html.map ReviewMsg (Review.view model.context.settings.deferDays (model.session /= Nothing) model.review)

        Page.Add ->
            div [ class "add-page" ]
                [ Html.map AddMsg (Add.view model.add)
                , Html.map DraftsMsg (Drafts.view model.drafts)
                ]

        Page.Stats ->
            div [ class "stats-card" ] [ Html.map StatsMsg (Stats.view model.stats) ]

        Page.Account ->
            case model.session of
                Just session ->
                    Html.map AccountSettingsMsg (AccountSettings.view session model.accountSettings)

                Nothing ->
                    Html.map AuthMsg (Auth.view model.auth)

        Page.Settings ->
            div [ class "settings-body" ]
                [ Html.map SettingsMsg (Settings.view model.settings)
                , div [ class "settings-section" ]
                    [ h3 [ class "history-heading" ] [ text "Data" ]
                    , div [ class "settings-fields" ]
                        [ div [ class "settings-field" ]
                            [ div [ class "settings-actions" ]
                                [ button [ class "button-ghost", onClick ExportDataClicked ] [ text "Export data" ]
                                , button [ class "button-ghost", onClick ImportDataClicked ] [ text "Import data" ]
                                ]
                            ]
                        ]
                    ]
                ]


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Store.loaded StoreLoaded
        , Sub.map LocalOpsMsg (LocalOps.subscriptions model.session)
        , Sub.map AddMsg (Add.subscriptions model.add)
        , Sub.map DraftsMsg (Drafts.subscriptions model.drafts)
        , Ai.pdfDropped PdfDropped
        , Sub.map ReviewMsg (Review.subscriptions model.review)
        , Sub.map SettingsMsg (Settings.subscriptions model.settings)
        , Data.importLoaded GotImportedJson
        , Zoom.applied Rerender
        , Theme.applied Rerender
        , Port.windowFocusChanged WindowFocused
        , Db.failed StorageFailed
        , DeepLink.opened DeepLinked
        , Browser.Events.onKeyDown (Decode.map KeyPressed Keys.decoder)
        ]
