{- | 読み取りモデル：仕訳の一覧（FR-TRC-001）。

「どんな仕訳があるか」に、由来（何から作られたか）と取消の関係を添えて答える。
取り消された仕訳も消さずに示す（訂正は新しい記録で行う）。
-}
module Owl.Query.JournalView
    ( JournalRow (..)
    , journalView
    )
where

import Data.List (sortOn)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Domain.Ledger.Journal
    ( EntryId
    , EntryStatus
    , LedgerState
    , Origin
    , accountingDate
    , debitTotal
    , description
    , entryId
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , origin
    , reversedBy
    )


data JournalRow = JournalRow
    { rowEntry :: EntryId
    , rowDate :: Day
    , rowDescription :: Text
    , rowStatus :: EntryStatus
    , rowAmount :: Integer
    -- ^ 借方の合計
    , rowOrigin :: Origin
    -- ^ 根拠：判断・手入力・取消・訂正のどれから作られたか
    , rowReversedBy :: Maybe EntryId
    }
    deriving stock (Eq, Show)


-- | 下書きと確定済みの仕訳を、会計日の順に並べる。
journalView :: LedgerState -> [JournalRow]
journalView ledger =
    sortOn
        (\r -> (rowDate r, rowEntry r))
        (map toRow (findPostedEntries ledger <> findDraftEntries ledger))
    where
        toRow e =
            JournalRow
                { rowEntry = entryId e
                , rowDate = accountingDate e
                , rowDescription = description e
                , rowStatus = entryStatus e
                , rowAmount = debitTotal e
                , rowOrigin = origin e
                , rowReversedBy = reversedBy e
                }
