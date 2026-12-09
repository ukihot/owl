-- | プレゼンター：仕訳の一覧（読み取りモデル 'Owl.Query.JournalView'）を表の行にする（FR-TRC-001）。
module Owl.Interface.Presenter.Journal.JournalList
    ( RowView (..)
    , JournalScreen (..)
    , journalRows
    , presentJournal
    , groupDigits
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Application.Port.Resolve.Reference (displayEntryIn)
import Owl.Domain.Ledger.Journal (LedgerState, Origin (..))
import Owl.Interface.Catalog.Journal.JournalList
import Owl.Interface.Catalog.Keys (hintLine, journalKeys)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Controller.Keys (keyHints)
import Owl.Query.JournalView (JournalRow (..), journalView)


-- | 一覧の 1 行。@rowRef@ は帳簿内で一意な短縮 ID（取消の対象に使う）。
data RowView = RowView
    { rowRef :: Text
    , rowCells :: [Text]
    }
    deriving stock (Eq, Show)


-- | 一覧の画面：題・枠の名前・空のときの案内・操作の案内・行。
data JournalScreen = JournalScreen
    { screenTitle :: Text
    , screenLabel :: Text
    , screenEmpty :: Text
    , screenHelp :: Text
    , screenRows :: [RowView]
    }
    deriving stock (Eq, Show)


-- | 開いている帳簿の名前（まだなければ 'Nothing'）と仕訳。
presentJournal :: Language -> Maybe Text -> LedgerState -> JournalScreen
presentJournal lang name ledger =
    JournalScreen
        (maybe appTitle bookTitle name)
        (say JournalLabel)
        (say NoEntriesYet)
        (hintLine (keyHints (journalKeys lang)))
        (journalRows lang ledger)
    where
        say = journalText lang


-- | 日付・短縮 ID・状態・金額・摘要・取消の関係。
journalRows :: Language -> LedgerState -> [RowView]
journalRows lang ledger = map toView (journalView ledger)
    where
        say = journalText lang
        display = displayEntryIn ledger
        toView row =
            RowView
                (display (rowEntry row))
                [ T.show (rowDate row)
                , display (rowEntry row)
                , say (StatusText (rowStatus row))
                , groupDigits (rowAmount row)
                , rowDescription row
                , relation row
                ]
        relation row = case (rowReversedBy row, rowOrigin row) of
            (Just r, _) -> say (ReversedBy (display r))
            (Nothing, ReversalOf e _) -> say (Reverses (display e))
            (Nothing, CorrectionOf e _ _) -> say (Corrects (display e))
            (Nothing, AdjustmentOf e _) -> say (Adjusts (display e))
            _ -> mempty
