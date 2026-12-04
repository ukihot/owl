-- | TUI のアプリケーション：画面の状態とキー操作を、コントローラー・セッション・プレゼンター・View につなぐ。
module Owl.Interface.Tui
    ( FormKind (..)
    , submit
    , runTui
    )
where

import Brick.Focus (FocusRing, focusGetCurrent, focusNext, focusPrev, focusRing, focusRingCursor)
import Brick.Main (App (..), defaultMain, halt)
import Brick.Types (BrickEvent (..), EventM, Widget, nestEventM')
import Brick.Widgets.Edit (Editor, editorText, getEditContents, handleEditorEvent)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (get, put)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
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
import Owl.Interface.Controller.Book.CreateBook (bookFields, bookUseCase)
import Owl.Interface.Controller.Form (FieldError, Form, UseCase)
import Owl.Interface.Controller.Journal.ReverseJournal (reversalFields, reversalUseCase)
import Owl.Interface.Controller.Transaction.RecordTransaction
    ( transactionFields
    , transactionUseCase
    )
import Owl.Interface.Presenter.Book.CreateBook (presentCreatedBook)
import Owl.Interface.Presenter.Failure (presentFailure, presentFieldErrors)
import Owl.Interface.Presenter.Journal.JournalList (RowView (..), journalRows)
import Owl.Interface.Presenter.Journal.ReverseJournal (presentReversed)
import Owl.Interface.Presenter.Notice (Notice (..))
import Owl.Interface.Presenter.Transaction.RecordTransaction (presentRecorded)
import Owl.Interface.Session
import Owl.Interface.View.Form (drawForm)
import Owl.Interface.View.Journal.JournalList (drawJournal)
import Owl.Interface.View.Name (Name (..))
import Owl.Interface.View.Theme (attributes)


data FormKind = BookForm | TransactionForm | ReversalForm
    deriving stock (Eq, Show)


{- | 入力欄を送る：コントローラーで詰め替え、ユースケースを実行して保存し、結果をプレゼンターで示す。
失敗したら帳簿は変わらず、セッションも返さない。
-}
submit :: Session -> FormKind -> Form -> IO (Maybe Session, Notice)
submit session kind form = case kind of
    BookForm -> run presentCreatedBook (bookUseCase form)
    TransactionForm -> run presentRecorded (transactionUseCase form)
    ReversalForm -> run presentReversed (reversalUseCase form)
    where
        run :: (r -> Notice) -> Either [FieldError] (UseCase r) -> IO (Maybe Session, Notice)
        run present = \case
            Left errors -> pure (Nothing, presentFieldErrors errors)
            Right useCase ->
                either (\e -> (Nothing, presentFailure e)) (\(next, r) -> (Just next, present r))
                    <$> runUseCase session useCase


data Mode
    = Browsing
    | Filling FormKind (FocusRing Name) [(Text, Editor Text Name)]


data Tui = Tui
    { session :: Session
    , mode :: Mode
    , selected :: Int
    , notice :: Maybe Notice
    , today :: Day
    }


fillOut :: FormKind -> [(Text, Text)] -> Mode
fillOut kind fields =
    Filling
        kind
        (focusRing names)
        [(label, editorText n (Just 1) value) | (n, (label, value)) <- zip names fields]
    where
        names = map FieldName [0 .. length fields - 1]


rows :: Tui -> [RowView]
rows = journalRows . bookLedger . sessionState . session


hasBook :: Tui -> Bool
hasBook = not . isNothing . bookIdentity . sessionState . session


app :: App Tui () Name
app =
    App
        { appDraw = draw
        , appChooseCursor = \t -> case mode t of
            Filling _ ring _ -> focusRingCursor (const ring) t
            Browsing -> const Nothing
        , appHandleEvent = handle
        , appStartEvent = pure ()
        , appAttrMap = const attributes
        }


draw :: Tui -> [Widget Name]
draw t = pure case mode t of
    Browsing -> drawJournal title (rows t) (selected t) (notice t)
    Filling kind ring fields -> drawForm (formTitle kind) ring fields (notice t)
    where
        title = case bookIdentity (sessionState (session t)) of
            Just book -> "owl · " <> bookName (bookContents book)
            Nothing -> "owl"
        formTitle = \case
            BookForm -> "Create a book"
            TransactionForm -> "Record a transaction"
            ReversalForm -> "Reverse a journal entry"


handle :: BrickEvent Name () -> EventM Name Tui ()
handle event = do
    t <- get
    case (mode t, event) of
        (Browsing, VtyEvent (Vty.EvKey key [])) -> browse t key
        (Filling kind ring fields, VtyEvent (Vty.EvKey key [])) -> fill t kind ring fields key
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
            _ -> pure ()
        fill t kind ring fields = \case
            Vty.KEsc
                | hasBook t -> put t {mode = Browsing, notice = Nothing}
                | otherwise -> halt
            Vty.KChar '\t' -> put t {mode = Filling kind (focusNext ring) fields}
            Vty.KBackTab -> put t {mode = Filling kind (focusPrev ring) fields}
            Vty.KEnter -> do
                let
                    form = Map.fromList [(label, T.concat (getEditContents e)) | (label, e) <- fields]
                (next, shown) <- liftIO (submit (session t) kind form)
                put case next of
                    Just s -> t {session = s, mode = Browsing, notice = Just shown}
                    Nothing -> t {notice = Just shown}
            _ -> do
                edited <- traverse (editFocused (focusGetCurrent ring)) (zip [0 ..] fields)
                put t {mode = Filling kind ring edited}
        editFocused current (i, (label, editor))
            | current == Just (FieldName i) = (label,) <$> nestEventM' editor (handleEditorEvent event)
            | otherwise = pure (label, editor)


-- | @owl [帳簿のフォルダ]@。フォルダを省略したら作業中のフォルダを帳簿として開く。
runTui :: [String] -> IO ()
runTui args = do
    name <- maybe "owner" T.pack <$> firstJust [lookupEnv "USERNAME", lookupEnv "USER"]
    actor <- either (\e -> failWith [T.pack (show e)]) pure (mkUser name)
    day <- localDay . zonedTimeToLocalTime <$> getZonedTime
    opened <- openSession actor root
    case opened of
        Left e -> failWith (noticeLines (presentFailure (NotSaved e)))
        Right s ->
            void
                ( defaultMain
                    app
                    ( Tui
                        s
                        (if isNothing (bookIdentity (sessionState s)) then fillOut BookForm (bookFields day) else Browsing)
                        0
                        Nothing
                        day
                    )
                )
    where
        root = case args of
            [dir] -> dir
            _ -> "."
        firstJust = \case
            [] -> pure Nothing
            m : ms -> m >>= maybe (firstJust ms) (pure . Just)
        failWith ls = mapM_ (hPutStrLn stderr . T.unpack) ls >> exitFailure
