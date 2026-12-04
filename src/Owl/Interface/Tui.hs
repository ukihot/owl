-- | TUI のアプリケーション：画面の状態とキー操作を、コントローラー・セッション・プレゼンター・View につなぐ。
module Owl.Interface.Tui
    ( FormKind (..)
    , submit
    , runTui
    )
where

import Brick.BChan (BChan, newBChan, writeBChan, writeBChanNonBlocking)
import Brick.Focus (FocusRing, focusGetCurrent, focusNext, focusPrev, focusRing, focusRingCursor)
import Brick.Main (App (..), customMainWithDefaultVty, halt)
import Brick.Types (BrickEvent (..), EventM, Widget, nestEventM')
import Brick.Widgets.Edit (Editor, editorText, getEditContents, handleEditorEvent)
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (get, put)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Owl.Domain.Book (bookIdentity, bookLedger)
import Owl.Domain.Book.Settings (BookInput (..), bookContents)
import Owl.Domain.Shared.Actor (mkUser)
import Owl.Interface.Catalog.Book.CreateBook (bookFieldLabel, createBookTitle)
import Owl.Interface.Catalog.Form (formHelpText)
import Owl.Interface.Catalog.Journal.ReverseJournal (reversalFieldLabel, reverseJournalTitle)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Transaction.RecordTransaction
    ( recordTransactionTitle
    , transactionFieldLabel
    )
import Owl.Interface.Controller.Book.CreateBook (BookField, bookFields, bookUseCase)
import Owl.Interface.Controller.Form (FieldError, Form, UseCase)
import Owl.Interface.Controller.Journal.ReverseJournal
    ( ReversalField
    , reversalFields
    , reversalUseCase
    )
import Owl.Interface.Controller.Preferences.Settings (Direction (..), SettingsRow, adjust, moveRow)
import Owl.Interface.Controller.Transaction.RecordTransaction
    ( TransactionField
    , transactionFields
    , transactionUseCase
    )
import Owl.Interface.NetworkDemo (runNetworkDemo)
import Owl.Interface.Preferences
    ( Preferences (..)
    , defaultPreferences
    , loadPreferences
    , preferencesFile
    , savePreferences
    )
import Owl.Interface.Presenter.Book.CreateBook (presentCreatedBook)
import Owl.Interface.Presenter.Failure (presentFailure, presentFieldErrors)
import Owl.Interface.Presenter.Journal.JournalList
    ( JournalScreen (..)
    , RowView (..)
    , presentJournal
    )
import Owl.Interface.Presenter.Journal.ReverseJournal (presentReversed)
import Owl.Interface.Presenter.Network.Pulse (Source (..), presentPulse)
import Owl.Interface.Presenter.Notice (Notice (..))
import Owl.Interface.Presenter.Preferences.Settings
    ( presentPreferencesError
    , presentSaved
    , presentSettings
    )
import Owl.Interface.Presenter.Transaction.RecordTransaction (presentRecorded)
import Owl.Interface.Session
import Owl.Interface.View.Form (drawForm)
import Owl.Interface.View.Journal.JournalList (drawJournal)
import Owl.Interface.View.Name (Name (..))
import Owl.Interface.View.Network.Pulse (drawPulse)
import Owl.Interface.View.Preferences.Settings (drawSettings)
import Owl.Interface.View.Theme (attributes)
import Owl.Query.NetworkPulse (NetworkPulseView, Telemetry, emptyPulse, observe)


-- | 入力の画面の種類。入力欄の型 @f@ を画面ごとに決める。
data FormKind f where
    BookForm :: FormKind BookField
    TransactionForm :: FormKind TransactionField
    ReversalForm :: FormKind ReversalField


deriving stock instance Eq (FormKind f)


deriving stock instance Show (FormKind f)


formTitle :: Language -> FormKind f -> Text
formTitle lang = \case
    BookForm -> createBookTitle lang
    TransactionForm -> recordTransactionTitle lang
    ReversalForm -> reverseJournalTitle lang


fieldLabel :: Language -> FormKind f -> f -> Text
fieldLabel lang = \case
    BookForm -> bookFieldLabel lang
    TransactionForm -> transactionFieldLabel lang
    ReversalForm -> reversalFieldLabel lang


{- | 入力欄を送る：コントローラーで詰め替え、ユースケースを実行して保存し、結果をプレゼンターで示す。
失敗したら帳簿は変わらず、セッションも返さない。
-}
submit :: forall f. Language -> Session -> FormKind f -> Form f -> IO (Maybe Session, Notice)
submit lang session kind form = case kind of
    BookForm -> run (presentCreatedBook lang) (bookUseCase form)
    TransactionForm -> run (presentRecorded lang) (transactionUseCase form)
    ReversalForm -> run (presentReversed lang) (reversalUseCase form)
    where
        run :: (r -> Notice) -> Either [FieldError f] (UseCase r) -> IO (Maybe Session, Notice)
        run present = \case
            Left errors -> pure (Nothing, presentFieldErrors lang (fieldLabel lang kind) errors)
            Right useCase ->
                either (\e -> (Nothing, presentFailure lang e)) (\(next, r) -> (Just next, present r))
                    <$> runUseCase session useCase


data Mode where
    Browsing :: Mode
    Filling :: Ord f => FormKind f -> FocusRing Name -> [(f, Editor Text Name)] -> Mode
    -- | 編集中の設定（画面にはその場で反映し、Esc で戻す）。
    Setting :: SettingsRow -> Preferences -> Mode


data Tui = Tui
    { session :: Session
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
    }


-- | 画面の外から届く出来事：時間の経過と、hushway の通信の様子。
data TuiEvent
    = Tick
    | Heard Telemetry


fillOut :: Ord f => FormKind f -> [(f, Text)] -> Mode
fillOut kind fields =
    Filling
        kind
        (focusRing names)
        [(field, editorText n (Just 1) value) | (n, (field, value)) <- zip names fields]
    where
        names = map FieldName [0 .. length fields - 1]


-- | 画面に使う設定（設定の編集中は編集中の値）。
shown :: Tui -> Preferences
shown t = case mode t of
    Setting _ draft -> draft
    _ -> prefs t


language :: Tui -> Language
language = prefLanguage . shown


journal :: Tui -> JournalScreen
journal t = presentJournal (language t) (bookName . bookContents <$> bookIdentity state) (bookLedger state)
    where
        state = sessionState (session t)


rows :: Tui -> [RowView]
rows = screenRows . journal


hasBook :: Tui -> Bool
hasBook = not . isNothing . bookIdentity . sessionState . session


app :: App Tui TuiEvent Name
app =
    App
        { appDraw = draw
        , appChooseCursor = \t -> case mode t of
            Filling _ ring _ -> focusRingCursor (const ring) t
            _ -> const Nothing
        , appHandleEvent = handle
        , appStartEvent = pure ()
        , appAttrMap = attributes . prefTheme . shown
        }


draw :: Tui -> [Widget Name]
draw t =
    [ drawPulse 1 (presentPulse lang (source t) lifetime (clock t) (frame t) (pulse t))
    , case mode t of
        Browsing -> drawJournal (journal t) (selected t) (notice t)
        Filling kind ring fields ->
            drawForm
                (formTitle lang kind)
                (formHelpText lang)
                ring
                [(fieldLabel lang kind f, e) | (f, e) <- fields]
                (notice t)
        Setting row draft -> drawSettings (presentSettings row draft) (notice t)
    ]
    where
        lang = language t
        lifetime = fromIntegral (prefPulseSeconds (shown t))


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
        (Browsing, VtyEvent (Vty.EvKey key [])) -> browse t key
        (Filling kind ring fields, VtyEvent (Vty.EvKey key [])) -> fill t kind ring fields key
        (Setting row draft, VtyEvent (Vty.EvKey key [])) -> setting t row draft key
        _ -> pure ()
    where
        browse t = \case
            Vty.KChar 'q' -> halt
            Vty.KEsc -> halt
            Vty.KDown -> put t {selected = min (length (rows t) - 1) (selected t + 1)}
            Vty.KUp -> put t {selected = max 0 (selected t - 1)}
            Vty.KChar 'n' -> put t {mode = fillOut TransactionForm (transactionFields (today t)), notice = Nothing}
            Vty.KChar 'r' -> case drop (selected t) (rows t) of
                row : _ -> put t {mode = fillOut ReversalForm (reversalFields (rowRef row) (today t)), notice = Nothing}
                [] -> pure ()
            Vty.KChar 's' -> put t {mode = Setting minBound (prefs t), notice = Nothing}
            _ -> pure ()
        fill
            :: Ord f
            => Tui -> FormKind f -> FocusRing Name -> [(f, Editor Text Name)] -> Vty.Key -> EventM Name Tui ()
        fill t kind ring fields = \case
            Vty.KEsc
                | hasBook t -> put t {mode = Browsing, notice = Nothing}
                | otherwise -> halt
            Vty.KChar '\t' -> put t {mode = Filling kind (focusNext ring) fields}
            Vty.KBackTab -> put t {mode = Filling kind (focusPrev ring) fields}
            Vty.KEnter -> do
                let
                    form = Map.fromList [(f, T.concat (getEditContents e)) | (f, e) <- fields]
                (next, said) <- liftIO (submit (language t) (session t) kind form)
                put case next of
                    Just s -> t {session = s, mode = Browsing, notice = Just said}
                    Nothing -> t {notice = Just said}
            _ -> do
                edited <- traverse (editFocused (focusGetCurrent ring)) (zip [0 ..] fields)
                put t {mode = Filling kind ring edited}
        setting t row draft = \case
            Vty.KEsc -> put t {mode = Browsing, notice = Nothing}
            Vty.KUp -> put t {mode = Setting (moveRow Previous row) draft}
            Vty.KDown -> put t {mode = Setting (moveRow Next row) draft}
            Vty.KLeft -> put t {mode = Setting row (adjust row Previous draft)}
            Vty.KRight -> put t {mode = Setting row (adjust row Next draft)}
            Vty.KEnter -> do
                saved <- liftIO (savePreferences (prefsFile t) draft)
                -- 保存できなくても、終了するまでは選んだ設定を使う（そのことを知らせる）
                put
                    t
                        { prefs = draft
                        , mode = Browsing
                        , notice = Just (either (presentPreferencesError lang) (const (presentSaved lang)) saved)
                        }
                where
                    lang = prefLanguage draft
            _ -> pure ()
        editFocused :: Maybe Name -> (Int, (f, Editor Text Name)) -> EventM Name Tui (f, Editor Text Name)
        editFocused current (i, (field, editor))
            | current == Just (FieldName i) = (field,) <$> nestEventM' editor (handleEditorEvent event)
            | otherwise = pure (field, editor)


{- | @owl [--network-demo] [帳簿のフォルダ]@。フォルダを省略したら作業中のフォルダを帳簿として開く。
@--network-demo@ は右下の通信の表示に偽の通信を流す（設計書 11.7.1）。
-}
runTui :: [String] -> IO ()
runTui args = do
    name <- maybe "owner" T.pack <$> firstJust [lookupEnv "USERNAME", lookupEnv "USER"]
    actor <- either (\e -> failWith [T.pack (show e)]) pure (mkUser name)
    day <- localDay . zonedTimeToLocalTime <$> getZonedTime
    opened <- openSession actor root
    now <- getCurrentTime
    file <- preferencesFile
    loaded <- loadPreferences file
    let
        chosen = either (const defaultPreferences) id loaded
        warning = either (Just . presentPreferencesError (prefLanguage chosen)) (const Nothing) loaded
    case opened of
        Left e -> failWith (noticeLines (presentFailure (prefLanguage chosen) (NotSaved e)))
        Right s -> do
            events <- newBChan 64
            void (forkIO (ticking events))
            when demo (void (forkIO (runNetworkDemo (void . writeBChanNonBlocking events . Heard))))
            (_, vty) <-
                customMainWithDefaultVty
                    (Just events)
                    app
                    ( Tui
                        s
                        (if isNothing (bookIdentity (sessionState s)) then fillOut BookForm (bookFields day) else Browsing)
                        0
                        warning
                        day
                        emptyPulse
                        (if demo then Demo else Live)
                        now
                        0
                        chosen
                        file
                    )
            Vty.shutdown vty
    where
        demo = "--network-demo" `elem` args
        root = case filter (/= "--network-demo") args of
            [dir] -> dir
            _ -> "."
        -- ponytail: 表示の有無にかかわらず一定間隔で描き直す。負荷が問題になれば行があるときだけにする
        ticking :: BChan TuiEvent -> IO ()
        ticking events = forever (writeBChan events Tick >> threadDelay 120000)
        firstJust = \case
            [] -> pure Nothing
            m : ms -> m >>= maybe (firstJust ms) (pure . Just)
        failWith ls = mapM_ (hPutStrLn stderr . T.unpack) ls >> exitFailure
