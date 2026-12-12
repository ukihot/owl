-- | TUI のアプリケーション：画面の状態とキー操作を、コントローラー・セッション・プレゼンター・View につなぐ。
module Interface.Tui
    ( FormKind (..)
    , submit
    , NetworkFeed (..)
    , runTui
    , failLaunch
    , failDevice
    )
where

import Brick.BChan (BChan, newBChan, writeBChan, writeBChanNonBlocking)
import Brick.Focus (FocusRing, focusGetCurrent, focusNext, focusPrev, focusRing, focusRingCursor)
import Brick.Keybindings (handleKey)
import Brick.Main (App (..), customMainWithDefaultVty, halt)
import Brick.Types (BrickEvent (..), EventM, Widget, nestEventM')
import Brick.Widgets.Core (Padding (..), padBottom, vBox)
import Brick.Widgets.Edit (Editor, applyEdit, editorText, getEditContents, handleEditorEvent)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception
    ( SomeAsyncException
    , SomeException
    , bracket
    , fromException
    , throwIO
    , tryJust
    )
import Control.Monad (forever, unless, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (get, put)
import Data.List (findIndex)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Data.UUID.Types (UUID)
import Data.Version (showVersion)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Zipper qualified as Zipper
import Graphics.Vty qualified as Vty

import Domain.Book (BookState, bookIdentity, bookLedger)
import Domain.Book.Settings (BookInput (..), bookContents)
import Domain.Shared.Actor (mkUser)
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Header (crumbSeparator, versionLabel)
import Interface.Catalog.Keys
    ( formKeys
    , hintLine
    , journalKeys
    , lookupKeys
    , masterKeys
    , settingsKeys
    )
import Interface.Catalog.Language (Language)
import Interface.Catalog.Launch (deviceUnusableText, launchErrorText, usageText)
import Interface.Cli (LaunchError)
import Interface.Controller.Book.CreateBook (bookFields, bookUseCase)
import Interface.Controller.Book.Recovery (recoveryFields)
import Interface.Controller.Form (FormKey (..))
import Interface.Controller.Journal.JournalList (JournalKey (..))
import Interface.Controller.Journal.ReverseJournal (reversalFields)
import Interface.Controller.Keys (ScreenKeys, keyHints, screenDispatcher)
import Interface.Controller.Master.Lookup (Lookup, LookupKey (..), suggestionLimit)
import Interface.Controller.Master.MasterList
    ( MasterKey (..)
    , MasterTab (..)
    , moveSelection
    , nextTab
    , previousTab
    )
import Interface.Controller.Preferences.Settings
    ( Direction (..)
    , SettingsKey (..)
    , SettingsRow
    , adjust
    , moveRow
    )
import Interface.Controller.Transaction.RecordTransaction (transactionFields)
import Interface.Forms
import Interface.Preferences
    ( Preferences (..)
    , defaultPreferences
    , loadPreferences
    , preferencesFile
    , savePreferences
    )
import Interface.Presenter.Activity (presentActivity)
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Journal.JournalList
    ( JournalScreen (..)
    , RowView (..)
    , presentJournal
    )
import Interface.Presenter.Master.Lookup (LookupItem (..), LookupScreen (..), presentLookup)
import Interface.Presenter.Master.MasterList
    ( MasterItem
    , MasterRow (..)
    , MasterScreen (..)
    , presentMaster
    )
import Interface.Presenter.Network.Pulse (PulsePanel (..), Source (..), presentPulse)
import Interface.Presenter.Notice (Notice (..))
import Interface.Presenter.Preferences.Settings
    ( SettingsScreen (..)
    , presentPreferencesError
    , presentSaved
    , presentSettings
    )
import Interface.View.Form (belowField, drawForm, withPreface)
import Interface.View.Header (belowHeader, drawHeader)
import Interface.View.Journal.JournalList (drawJournal)
import Interface.View.Master.Lookup (drawLookup, drawSuggestions)
import Interface.View.Master.MasterList (drawMaster)
import Interface.View.Name (Name (..))
import Interface.View.Network.Pulse (drawPulse)
import Interface.View.Notice (drawFooter)
import Interface.View.Preferences.Settings (drawSettings)
import Interface.View.Theme (attributes)
import Paths_owl (version)
import Query.NetworkPulse
    ( EngineStop
    , NetworkPulseView
    , Telemetry (Checked)
    , emptyPulse
    , loseEngine
    , observe
    )


-- | 入力欄の画面を閉じたとき（取消・送信の成功）に戻る画面。
data Back = ToJournal | ToMaster MasterTab Int


backMode :: Back -> Mode
backMode = \case
    ToJournal -> Browsing
    ToMaster tab row -> Viewing tab row


-- | 入力欄の画面で選んでいる一覧（FR-MST-007）：欄の下の候補か、重ねて開いたマスタ。選んでいる位置を持つ。
data Picking = Suggesting Int | Consulting Int


data Mode where
    Browsing :: Mode
    Filling
        :: Ord f => FormKind f -> Back -> FocusRing Name -> [(f, Editor Text Name)] -> Maybe Picking -> Mode
    -- | 編集中の設定（画面にはその場で反映し、Esc で戻す）。
    Setting :: SettingsRow -> Preferences -> Mode
    -- | マスタ画面：選んだタブと、表の中で選んだ行。
    Viewing :: MasterTab -> Int -> Mode


data Tui = Tui {
    openedBook :: OpenBook
    , mode :: Mode
    , selected :: Int
    , notice :: Maybe Notice
    , today :: Day
    , pulse :: NetworkPulseView
    , source :: Source
    , clock :: UTCTime
    , frame :: Int
    , prefs :: Preferences
    , prefsFile :: FilePath
    , pending :: Maybe (Activity, UTCTime)
    -- ^ 待っている遷移と、待ち始めた時刻
    , events :: BChan TuiEvent
    }


{- | 画面の外から届く出来事：時間の経過、hushway の通信の様子・停止、待っていた遷移の結果と、
遷移の処理の不具合（画面のスレッドで投げ直す）。
-}
data TuiEvent
    = Tick
    | Heard Telemetry
    | Lost EngineStop
    | Finished (Tui -> Tui)
    | Crashed SomeException


fillOut :: Ord f => FormKind f -> Back -> [(f, Text)] -> Mode
fillOut kind back fields =
    Filling
        kind
        back
        (focusRing names)
        [(field, editorText n (Just 1) value) | (n, (field, value)) <- zip names fields]
        Nothing
    where
        names = map FieldName [0 .. length fields - 1]


-- | 画面に使う設定（設定の編集中は編集中の値）。
shown :: Tui -> Preferences
shown t = case mode t of
    Setting _ draft -> draft
    _ -> prefs t


language :: Tui -> Language
language = prefLanguage . shown


bookState :: Tui -> BookState
bookState = openedState . openedBook


journal :: Tui -> JournalScreen
journal t = presentJournal (language t) (bookName . bookContents <$> bookIdentity state) (bookLedger state)
    where
        state = bookState t


rows :: Tui -> [RowView]
rows = screenRows . journal


master :: Tui -> MasterTab -> MasterScreen
master t tab = presentMaster (language t) tab (bookState t)


-- | マスタ画面を開く（最初は科目のタブ）。
openMaster :: Tui -> Tui
openMaster t = t {mode = Viewing AccountsTab 0, notice = Nothing}


-- | 表の @row@ 行目の項目（見出しの行なら 'Nothing'）。
itemAt :: MasterScreen -> Int -> Maybe MasterItem
itemAt screen row = case drop row (masterRows screen) of
    ItemRow item _ : _ -> Just item
    _ -> Nothing


hasBook :: Tui -> Bool
hasBook = not . isNothing . bookIdentity . bookState


-- | 選んでいる欄の位置・欄が受けるマスタ・打った文字（マスタを受けない欄なら 'Nothing'）。
lookupContext
    :: FormKind f -> FocusRing Name -> [(f, Editor Text Name)] -> Maybe (Int, Lookup, Text)
lookupContext kind ring fields = case focusGetCurrent ring of
    Just (FieldName i) -> case drop i fields of
        (field, editor) : _ -> (i,,T.strip (T.concat (getEditContents editor))) <$> fieldLookup kind field
        [] -> Nothing
    _ -> Nothing


-- | 欄の下に出す候補：打った文字から始まる項目（何も打っていなければ出さない）。
suggestions :: Tui -> Lookup -> Text -> [LookupItem]
suggestions t l typed
    | T.null typed = []
    | otherwise = take suggestionLimit (lookupItems (presentLookup (language t) l typed (bookState t)))


-- | 重ねて開くマスタ（全部の項目）。
consulted :: Tui -> Lookup -> LookupScreen
consulted t l = presentLookup (language t) l mempty (bookState t)


-- | 選んだ欄の値を、選んだ項目の値に置き換える（カーソルは末尾）。
fillIn :: Int -> Text -> [(f, Editor Text Name)] -> [(f, Editor Text Name)]
fillIn target value = zipWith put' [0 ..]
    where
        put' i (field, editor)
            | i == target =
                (field, applyEdit (const (Zipper.gotoEOL (Zipper.textZipper [value] (Just 1)))) editor)
            | otherwise = (field, editor)


app :: App Tui TuiEvent Name
app =
    App {
        appDraw = draw
        , appChooseCursor = \t -> case mode t of
            Filling _ _ ring _ _ -> focusRingCursor (const ring) t
            _ -> const Nothing
        , appHandleEvent = handle
        , appStartEvent = pure ()
        , appAttrMap = attributes . prefTheme . shown
        }


draw :: Tui -> [Widget Name]
draw t =
    drawPulse
        1
        activity
        panel
        : drawFooter footer
        : underHeader case mode t of
            Browsing -> [drawJournal (journal t) (selected t) (notice t)]
            Filling kind _ ring fields picking ->
                let
                    context = lookupContext kind ring fields
                    form =
                        withPreface (formPreface lang kind) $
                            drawForm
                                (formTitle lang kind)
                                ring
                                [(fieldLabel lang kind f, e) | (f, e) <- fields]
                                (notice t)
                    overlay = case (context, picking) of
                        (Just (_, l, _), Just (Consulting n)) -> [drawLookup (consulted t l) n]
                        (Just (i, l, typed), _) ->
                            [ belowField i (drawSuggestions items (suggesting picking))
                            | let
                                items = suggestions t l typed
                            , not (null items)
                            ]
                        (Nothing, _) -> []
                in
                    overlay <> [form]
            Setting row draft -> [drawSettings (presentSettings row draft) (notice t)]
            Viewing tab row -> [drawMaster (master t tab) row (notice t)]
    where
        lang = language t
        lifetime = fromIntegral (prefPulseSeconds (shown t))
        activity = presentActivity lang (clock t) (frame t) <$> pending t
        panel = presentPulse lang (source t) lifetime (clock t) (frame t) (pulse t)
        -- 右下の通信表示（行数＋状態）と最下行の操作案内の分だけ、画面の下部を空ける
        reserved = 1 + 1 + length (panelRows panel) + maybe 0 (const 1) activity
        -- 重ねる一覧は最上行の下へずらし、画面そのもの（最後のレイヤー）は最上行の下に並べる
        underHeader layers = case reverse layers of
            screen : overlays ->
                reverse (map belowHeader overlays)
                    <> [ padBottom (Pad reserved) $
                            vBox
                                [ drawHeader
                                    crumbSeparator
                                    (screenTitle (journal t) : crumbs (mode t))
                                    (versionLabel (T.pack (showVersion version)))
                                , screen
                                ]
                       ]
            [] -> []
        -- 今いる画面までの道筋
        crumbs = \case
            Browsing -> [screenLabel (journal t)]
            Viewing tab _ ->
                let
                    m = master t tab
                in
                    masterTitle m : [name | (name, True) <- masterTabs m]
            Setting row draft -> [settingsTitle (presentSettings row draft)]
            Filling kind back ring fields picking ->
                crumbs (backMode back)
                    <> [formTitle lang kind]
                    <> [ lookupTitleText (consulted t l)
                       | Just (Consulting _) <- [picking]
                       , Just (_, l, _) <- [lookupContext kind ring fields]
                       ]
        -- 操作の案内（最下行の左）
        footer = case mode t of
            Browsing -> screenHelp (journal t)
            Filling kind _ ring fields picking -> case picking of
                Just _ -> hintLine (keyHints (lookupKeys lang))
                Nothing -> hintLine (keyHints (formKeys lang (isJust (lookupContext kind ring fields))))
            Setting row draft -> settingsHelp (presentSettings row draft)
            Viewing tab _ -> masterHelp (master t tab)
        suggesting = \case
            Just (Suggesting n) -> Just n
            _ -> Nothing


handle :: BrickEvent Name TuiEvent -> EventM Name Tui ()
handle event = do
    t <- get
    case (mode t, event) of
        (_, AppEvent Tick) -> do
            now <- liftIO getCurrentTime
            put t {clock = now, frame = frame t + 1}
        (_, AppEvent (Heard tel)) -> do
            now <- liftIO getCurrentTime
            put t {clock = now, pulse = observe now tel (pulse t)}
        (_, AppEvent (Lost stop)) -> put t {pulse = loseEngine stop (pulse t)}
        (_, AppEvent (Finished done)) -> put (done t) {pending = Nothing}
        (_, AppEvent (Crashed e)) -> liftIO (throwIO e)
        -- 遷移を待つ間はキーを受け付けない（同じ操作を二重に送らない）
        (_, VtyEvent _) | isJust (pending t) -> pure ()
        (Browsing, VtyEvent (Vty.EvKey key [])) -> browse t key
        (Filling kind back ring fields picking, VtyEvent (Vty.EvKey key mods)) -> fill t kind back ring fields picking key mods
        (Setting row draft, VtyEvent (Vty.EvKey key [])) -> setting t row draft key
        (Viewing tab row, VtyEvent (Vty.EvKey key [])) -> viewing t tab row key
        _ -> pure ()
    where
        browse t key = void $ dispatch (journalKeys (language t)) key [] \case
            Quit -> halt
            JournalNext -> put t {selected = min (length (rows t) - 1) (selected t + 1)}
            JournalPrevious -> put t {selected = max 0 (selected t - 1)}
            NewTransaction ->
                put t {mode = fillOut TransactionForm ToJournal (transactionFields (today t)), notice = Nothing}
            ReverseSelected -> case drop (selected t) (rows t) of
                row : _ ->
                    put
                        t {mode = fillOut ReversalForm ToJournal (reversalFields (rowRef row) (today t)), notice = Nothing}
                [] -> pure ()
            OpenSettings -> put t {mode = Setting minBound (prefs t), notice = Nothing}
            OpenMasterFromJournal -> put (openMaster t)
        viewing t tab row key = void $ dispatch (masterKeys (language t) tab) key [] \case
            NextTab -> put t {mode = Viewing (nextTab tab) 0}
            PreviousTab -> put t {mode = Viewing (previousTab tab) 0}
            MasterNext -> put t {mode = Viewing tab (moveSelection count 1 row)}
            MasterPrevious -> put t {mode = Viewing tab (moveSelection count (-1) row)}
            CloseMaster -> put t {mode = Browsing, notice = Nothing}
            QuitFromMaster -> halt
            -- 編集の操作：選んだ行の項目の入力欄を開き、閉じたらこの行に戻る（FR-MST-008）
            action -> case masterForm (today t) tab (itemAt screen row) action of
                Just (Opening kind fields) -> put t {mode = fillOut kind (ToMaster tab row) fields, notice = Nothing}
                Nothing -> pure ()
            where
                screen = master t tab
                count = length (masterRows screen)
        fill
            :: Ord f
            => Tui
            -> FormKind f
            -> Back
            -> FocusRing Name
            -> [(f, Editor Text Name)]
            -> Maybe Picking
            -> Vty.Key
            -> [Vty.Modifier]
            -> EventM Name Tui ()
        fill t kind back ring fields picking key mods = case (context, picking) of
            -- 一覧から選んでいる：↑↓ で選び、Enter で欄に入れ、Esc で閉じる
            (Just (i, l, typed), Just p) -> do
                let
                    (items, index, again) = case p of
                        Suggesting n -> (suggestions t l typed, n, Suggesting)
                        Consulting n -> (lookupItems (consulted t l), n, Consulting)
                    pickAt q = put t {mode = Filling kind back ring fields q}
                    acceptWith ring' = case drop index items of
                        item : _ ->
                            put t {mode = Filling kind back ring' (fillIn i (itemValue item) fields) Nothing}
                        [] -> pickAt Nothing
                handled <- dispatch (lookupKeys (language t)) key mods \case
                    PickPrevious -> pickAt (Just (again (moveSelection (length items) (-1) index)))
                    PickNext -> pickAt (Just (again (moveSelection (length items) 1 index)))
                    PickAccept -> acceptWith ring
                    PickAcceptNext -> acceptWith (focusNext ring)
                    PickAcceptPrevious -> acceptWith (focusPrev ring)
                    PickClose -> pickAt Nothing
                -- 候補を選ぶ途中で文字を打てば、候補から欄に戻ってそのまま入力する（重ねたマスタでは受けない）
                unless handled case p of
                    Suggesting _ -> edit t kind back ring fields
                    Consulting _ -> pure ()
            _ -> do
                handled <- dispatch (formKeys (language t) (isJust context)) key mods \case
                    CancelForm
                        | hasBook t -> put t {mode = backMode back, notice = Nothing}
                        | otherwise -> halt
                    NextField -> put t {mode = Filling kind back (focusNext ring) fields Nothing}
                    PreviousField -> put t {mode = Filling kind back (focusPrev ring) fields Nothing}
                    -- 鍵のない帳簿のフォルダなら、先に復旧コードを示して確かめる（9.8.5）
                    SubmitForm
                        | BookForm <- kind
                        , isNothing (openedRepository (openedBook t))
                        , Right _ <- bookUseCase form -> do
                            code <- liftIO newRecoveryCode
                            put t {mode = fillOut (RecoveryForm code form) back recoveryFields, notice = Nothing}
                        | otherwise -> transit t (formActivity kind) do
                            (next, said) <- submit (language t) (openedBook t) kind form
                            pure \current -> case next of
                                Just s ->
                                    current {
                                        openedBook = s
                                        , mode = backMode back
                                        , notice = Just said
                                        , pulse = checked (clock current) s (pulse current)
                                        }
                                Nothing -> current {notice = Just said}
                    ChooseSuggestion -> case context of
                        Just (_, l, typed)
                            | not (null (suggestions t l typed)) ->
                                put t {mode = Filling kind back ring fields (Just (Suggesting 0))}
                        _ -> pure ()
                    -- 打った文字から始まる最初の項目を選んだ状態で開く
                    BrowseMaster -> case context of
                        Just (_, l, typed) ->
                            let
                                start = fromMaybe 0 (findIndex ((typed `T.isPrefixOf`) . itemValue) (lookupItems (consulted t l)))
                            in
                                put t {mode = Filling kind back ring fields (Just (Consulting start))}
                        Nothing -> pure ()
                -- 操作のキーでなければ、選んだ入力欄への入力
                unless handled (edit t kind back ring fields)
            where
                context = lookupContext kind ring fields
                form = Map.fromList [(f, T.concat (getEditContents e)) | (f, e) <- fields]
        edit
            :: Ord f
            => Tui -> FormKind f -> Back -> FocusRing Name -> [(f, Editor Text Name)] -> EventM Name Tui ()
        edit t kind back ring fields = do
            edited <- traverse (editFocused (focusGetCurrent ring)) (zip [0 ..] fields)
            put t {mode = Filling kind back ring edited Nothing}
        -- 編集中の設定は保存せずに捨ててマスタ画面を開く
        setting t row draft key = void $ dispatch (settingsKeys (language t)) key [] \case
            CancelSettings -> put t {mode = Browsing, notice = Nothing}
            SettingsPrevious -> put t {mode = Setting (moveRow Previous row) draft}
            SettingsNext -> put t {mode = Setting (moveRow Next row) draft}
            ValuePrevious -> put t {mode = Setting row (adjust row Previous draft)}
            ValueNext -> put t {mode = Setting row (adjust row Next draft)}
            OpenMasterFromSettings -> put (openMaster t)
            SaveSettings -> transit t SavingSettings do
                saved <- savePreferences (prefsFile t) draft
                -- 保存できなくても、終了するまでは選んだ設定を使う（そのことを知らせる）
                pure \current ->
                    current {
                        prefs = draft
                        , mode = Browsing
                        , notice = Just (either (presentPreferencesError lang) (const (presentSaved lang)) saved)
                        }
                where
                    lang = prefLanguage draft
        editFocused :: Maybe Name -> (Int, (f, Editor Text Name)) -> EventM Name Tui (f, Editor Text Name)
        editFocused current (i, (field, editor))
            | current == Just (FieldName i) = (field,) <$> nestEventM' editor (handleEditorEvent event)
            | otherwise = pure (field, editor)


-- | 画面のキーの一覧で振り分ける。受け付けたキーなら 'True'（衝突はテストで防ぎ、ここでは受け付けない）。
dispatch
    :: (Bounded k, Enum k, Ord k, Show k)
    => ScreenKeys k -> Vty.Key -> [Vty.Modifier] -> (k -> EventM Name Tui ()) -> EventM Name Tui Bool
dispatch keys key mods act = either (const (pure False)) (\d -> handleKey d key mods) (screenDispatcher keys act)


{- | IO の要る画面の遷移：@work@ を別のスレッドで実行し、終わるまで右下に処理中の行を出す（設計書 11.7.1）。
@work@ は遷移を、終わった時点の画面の状態に当てる関数で返す。待つ間に届いた通信の表示を失わないため。
IO の要らない遷移はその場で行う。
-}
transit :: Tui -> Activity -> IO (Tui -> Tui) -> EventM Name Tui ()
transit t activity work = do
    started <- liftIO getCurrentTime
    _ <- liftIO (forkIO (tryJust synchronous work >>= writeBChan (events t) . either Crashed Finished))
    put t {pending = Just (activity, started)}
    where
        synchronous e = maybe (Just e) (const Nothing) (fromException @SomeAsyncException e)


{- | 右下の通信の表示に流すもの（設計書 11.7.1）。何を流すか（hushway・偽の通信・なし）は起動する側が決め、
画面は hushway を知らない。@feedRun@ は届いた出来事と停止の理由を渡し続け、画面を閉じると止められる。
-}

-- | 正本の確認を、通信の出来事と同じ右下の欄に流す。
checked :: UTCTime -> OpenBook -> NetworkPulseView -> NetworkPulseView
checked now s v = foldl' (\w c -> observe now (Checked c) w) v (openedChecks s)


data NetworkFeed = NetworkFeed {
    feedSource :: Source
    , feedRun :: (Telemetry -> IO ()) -> (EngineStop -> IO ()) -> IO ()
    }


-- | 起動の引数の誤りを、利用者が選んだ言語で示して終わる。
failLaunch :: LaunchError -> IO a
failLaunch e = do
    lang <-
        prefLanguage . either (const defaultPreferences) id <$> (preferencesFile >>= loadPreferences)
    mapM_ (hPutStrLn stderr . T.unpack) [launchErrorText lang e, usageText lang]
    exitWith (ExitFailure 2)


-- | この端末の ID を使えないことを示して終わる（終了コード 4：環境の失敗）。
failDevice :: FilePath -> IO a
failDevice path = do
    lang <-
        prefLanguage . either (const defaultPreferences) id <$> (preferencesFile >>= loadPreferences)
    hPutStrLn stderr (T.unpack (deviceUnusableText lang path))
    exitWith (ExitFailure 4)


-- | 帳簿のフォルダ @root@ を、この端末（@peer@、鍵の置き場 @keys@）として開く。
runTui :: NetworkFeed -> KeyStore -> UUID -> FilePath -> IO ()
runTui feed keys peer root = do
    name <- maybe "owner" T.pack <$> firstJust [lookupEnv "USERNAME", lookupEnv "USER"]
    actor <- either (\e -> failWith [T.show e]) pure (mkUser name)
    day <- localDay . zonedTimeToLocalTime <$> getZonedTime
    opened <- openBook keys peer actor root
    now <- getCurrentTime
    file <- preferencesFile
    loaded <- loadPreferences file
    let
        chosen = either (const defaultPreferences) id loaded
        warning = either (Just . presentPreferencesError (prefLanguage chosen)) (const Nothing) loaded
    case opened of
        Left e -> failWith (noticeLines (presentFailure (prefLanguage chosen) plainLabels (NotSaved e)))
        Right s -> do
            events <- newBChan 64
            void (forkIO (ticking events))
            -- 出来事は詰まれば捨てる（表示だけ）。停止の理由は捨てない
            let
                network = feedRun feed (void . writeBChanNonBlocking events . Heard) (writeBChan events . Lost)
            (_, vty) <- bracket (forkIO network) killThread \_ ->
                customMainWithDefaultVty
                    (Just events)
                    app
                    ( Tui
                        s
                        ( if isNothing (bookIdentity (openedState s))
                            then fillOut BookForm ToJournal (bookFields day)
                            else Browsing
                        )
                        0
                        warning
                        day
                        (checked now s emptyPulse)
                        (feedSource feed)
                        now
                        0
                        chosen
                        file
                        Nothing
                        events
                    )
            Vty.shutdown vty
    where
        -- ponytail: 表示の有無にかかわらず一定間隔で描き直す。負荷が問題になれば行があるときだけにする
        ticking :: BChan TuiEvent -> IO ()
        ticking events = forever (writeBChan events Tick >> threadDelay 120000)
        firstJust = \case
            [] -> pure Nothing
            m : ms -> m >>= maybe (firstJust ms) (pure . Just)
        failWith ls = mapM_ (hPutStrLn stderr . T.unpack) ls >> exitFailure
