{- | 読み取りモデル：定期取引の発生回（設計書 6.24.3、MG9・MG10）。

未処理の発生回（発生日が到来し、確定した仕訳がないもの）を導出する。
下書きは証憑の受領の代わりにならないため、証憑未確認を明示する
（仕訳自体は証憑への参照を持たないので、発生回の下書きは常に未確認）。
-}
module Query.RecurringView
    ( OccurrenceStatus (..)
    , RecurringOccurrenceView (..)
    , recurringView
    )
where

import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day, addDays)

import Domain.Ledger.JournalEntry
    ( EntryId
    , EntryStatus (..)
    , LedgerState
    , Origin (..)
    , entryId
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , origin
    )
import Domain.Management
    ( ManagementState
    , RecurringStatus (..)
    , findAllRecurring
    , occurrences
    , recurringContent
    , recurringStatus
    , riEndsOn
    , riStartsOn
    )
import Domain.Management.Tags (Occurrence (..))
import Domain.Shared.DateRange (mkDateRange)


data OccurrenceStatus
    = Unprocessed
    | DraftedOccurrence EntryId
    | PostedOccurrence EntryId
    | Upcoming
    deriving stock (Eq, Show)


data RecurringOccurrenceView = RecurringOccurrenceView {
    rovOccurrence :: Occurrence
    , rovStatus :: OccurrenceStatus
    , rovEvidenceMissing :: Bool
    }
    deriving stock (Eq, Show)


-- | 今日を基準に、開始から終了（なければ今日の 1 年先）までの発生回。
recurringView :: Day -> ManagementState -> LedgerState -> [RecurringOccurrenceView]
recurringView today state ledger =
    [ RecurringOccurrenceView occ (statusOf occ) True
    | rec <- findAllRecurring state
    , recurringStatus rec == RecurringActive
    , let
        input = recurringContent rec
        from = riStartsOn input
        to = fromMaybe (addDays 365 today) (riEndsOn input)
    , Just range <- [mkDateRange from to]
    , occ <- occurrences rec range
    ]
    where
        statusOf occ
            | Just i <- postedOf occ = PostedOccurrence i
            | Just i <- draftedOf occ = DraftedOccurrence i
            | occurrenceDay occ <= today = Unprocessed
            | otherwise = Upcoming
        postedOf occ =
            case [entryId e | e <- findPostedEntries ledger, origin e == FromRecurrence occ] of
                i : _ -> Just i
                [] -> Nothing
        draftedOf occ =
            case [ entryId e
                 | e <- findDraftEntries ledger
                 , entryStatus e == Draft
                 , origin e == FromRecurrence occ
                 ] of
                i : _ -> Just i
                [] -> Nothing
