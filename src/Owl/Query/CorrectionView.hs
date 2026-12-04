-- | 締め済み期間の記録の訂正を、当期訂正と再開訂正に分けて示す（設計書 6.17.6 K11, FR-COR-013）。
module Owl.Query.CorrectionView
    ( CorrectionTiming (..)
    , correctionTiming
    )
where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Time.Calendar (Day)

import Data.Set qualified as Set

import Owl.Domain.Book (BookState, bookClosings, bookLedger, bookYears)
import Owl.Domain.Closing (CloseId)
import Owl.Domain.Ledger.Journal (EntryId, Origin (..), accountingDate, findEntry, origin)
import Owl.Domain.Period.FiscalYear (PeriodId, PeriodLookupResult (..), findPeriod)
import Owl.Domain.Shared.DateRange (containsDay)
import Owl.Domain.Shared.Reason (Reason)

import Owl.Domain.Closing qualified as Closing


data CorrectionTiming
    = -- | 元仕訳の期間は締められていない
      InOpenPeriod
    | -- | 当期訂正：元仕訳の期間は締め済みのまま、後の期間に記録した
      PriorPeriodCorrection PeriodId
    | -- | 再開訂正：元仕訳の期間の締めを再開し、その期間内に記録した
      ReopenedCorrection CloseId Reason
    deriving stock (Eq, Show)


{- | 取消・訂正・差額修正の仕訳が、元仕訳の期間をどう直したか。それ以外の仕訳には 'Nothing'。
記録の構造は同じで、区別は導出だけで行う。訂正を記録した時点の区別を問うには、その Tx までの状態（'Owl.Query.History.asRecordedAt'）を渡す。
-}
correctionTiming :: BookState -> EntryId -> Maybe CorrectionTiming
correctionTiming state i = do
    entry <- findEntry i ledger
    target <- case origin entry of
        ReversalOf t _ -> Just t
        CorrectionOf t _ _ -> Just t
        AdjustmentOf t _ -> Just t
        _ -> Nothing
    original <- findEntry target ledger
    InPeriod amended _ <- Just (periodOf (accountingDate original))
    InPeriod recorded _ <- Just (periodOf (accountingDate entry))
    pure $
        if amended /= recorded && Set.member amended (Closing.closedPeriods closings)
            then PriorPeriodCorrection amended
            else case reopenedCovering (accountingDate original) of
                (close, why) : _ | amended == recorded -> ReopenedCorrection close why
                _ -> InOpenPeriod
    where
        ledger = bookLedger state
        closings = bookClosings state
        periodOf day = findPeriod (Closing.closedPeriods closings) day (bookYears state)
        reopenedCovering :: Day -> [(CloseId, Reason)]
        reopenedCovering day =
            [ (Closing.closeId c, why)
            | c <- sortOn (Down . Closing.closeSequence) (Closing.allCloses closings)
            , Closing.Reopened why <- [Closing.closeStatus c]
            , containsDay (Closing.closeCoverage c) day
            ]
