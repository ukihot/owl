-- | プレゼンター：仕訳の一覧（読み取りモデル 'Owl.Query.JournalView'）を表の行にする（FR-TRC-001）。
module Owl.Interface.Presenter.Journal.JournalList
    ( RowView (..)
    , journalRows
    , groupDigits
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Application.Port.Resolve.Reference (displayEntryIn)
import Owl.Domain.Ledger.Journal (EntryStatus (..), LedgerState, Origin (..))
import Owl.Query.JournalView (JournalRow (..), journalView)


-- | 一覧の 1 行。@rowRef@ は帳簿内で一意な短縮 ID（取消の対象に使う）。
data RowView = RowView
    { rowRef :: Text
    , rowCells :: [Text]
    }
    deriving stock (Eq, Show)


-- | 日付・短縮 ID・状態・金額・摘要・取消の関係。
journalRows :: LedgerState -> [RowView]
journalRows ledger = map toView (journalView ledger)
    where
        display = displayEntryIn ledger
        toView row =
            RowView
                (display (rowEntry row))
                [ T.pack (show (rowDate row))
                , display (rowEntry row)
                , case rowStatus row of
                    Posted -> "posted"
                    Draft -> "draft"
                , groupDigits (rowAmount row)
                , rowDescription row
                , relation row
                ]
        relation row = case (rowReversedBy row, rowOrigin row) of
            (Just r, _) -> "reversed by " <> display r
            (Nothing, ReversalOf e _) -> "reverses " <> display e
            (Nothing, CorrectionOf e _ _) -> "corrects " <> display e
            (Nothing, AdjustmentOf e _) -> "adjusts " <> display e
            _ -> ""


groupDigits :: Integer -> Text
groupDigits n
    | n < 0 = "-" <> groupDigits (negate n)
    | otherwise = T.reverse (T.intercalate "," (T.chunksOf 3 (T.reverse (T.pack (show n)))))
