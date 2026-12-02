{- | 消込の可否を判断するドメインサービス（設計書 6.9.3 C1〜C4）。

消込自身で判断できる規則（充当が空でない、同じ明細を両側に置かない等）は 'createClearing' が持つ。
ここで扱うのは、台帳・科目表・会計期間・他の消込を読む必要がある規則である。
検証に使うのは書き込み側の状態だけで、読み取りモデルには依存しない（設計書 4.4 規則2）。
-}
module Owl.Domain.Clearing.ClearingService
    ( ClearingContext (..)
    , validateClearing
    , validateCancellation
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (nub)
import Data.Time.Calendar (Day)

import Owl.Domain.Book.Account (ChartState, findAccount, openItem, postable)
import Owl.Domain.Clearing.Clearing
import Owl.Domain.Clearing.OpenItem
import Owl.Domain.Ledger.JournalEntry (LedgerState)
import Owl.Domain.Period.FiscalYear (PeriodLookupResult (..), PeriodStatus (..))
import Owl.Domain.Shared.Money (minor, toMoney)


-- | 消込の検証に必要な他コンテキストの読み取り専用の情報。
data ClearingContext = ClearingContext
    { chartState :: ChartState
    , ledgerState :: LedgerState
    , findPeriodOfDay :: Day -> PeriodLookupResult
    }


{- | 消込を確定してよいかを、違反をすべて集めて返す（C1〜C4）。
@state@ は、この消込を含まない既存の消込の状態。
-}
validateClearing :: ClearingContext -> ClearingState -> Clearing -> [ClearingError]
validateClearing ctx state c =
    accountViolation
        <> nub (concatMap relationViolations (allocationList c))
        <> overClearing
        <> periodViolation ctx (appliedOn c)
    where
        item = findOpenItem (chartState ctx) (ledgerState ctx)

        accountViolation = case findAccount (clearingAccount c) (chartState ctx) of
            Just a | openItem a && postable a -> []
            _ -> [NotOpenItemAccount (clearingAccount c)]

        -- C1, C3：明細が同じ科目の未消込明細で、置かれた側の種類が正しく、適用日が明細の日付以降であること
        relationViolations a = slot (origination a) Origination <> slot (resolution a) Resolution
        slot l expected = case item l of
            Nothing -> [NotOpenItem l]
            Just i ->
                [WrongAccount l | itemAccount i /= clearingAccount c]
                    <> [WrongKind l expected | itemAccount i == clearingAccount c, itemKind i /= expected]
                    <> [AppliedBeforeLine l (itemDate i) | appliedOn c < itemDate i]

        -- C2：明細ごとに、既存の有効な充当とこの消込の充当の合計が当初金額を超えないこと
        touched = nubOrd (concatMap (\a -> [origination a, resolution a]) (allocationList c))
        overClearing =
            [ OverClearing l remaining requested
            | l <- touched
            , Just i <- [item l]
            , let
                original = minor (toMoney (originalAmount i))
                already = sum (map (calculateAllocatedOn l) (findActiveClearingsOn l state))
                remaining = original - already
                requested = calculateAllocatedOn l c
            , requested > remaining
            ]


-- | 消込を取り消してよいか（C4：締め済み期間の未消込状態を後から変えない）。
validateCancellation :: ClearingContext -> Clearing -> [ClearingError]
validateCancellation ctx c = periodViolation ctx (appliedOn c)


periodViolation :: ClearingContext -> Day -> [ClearingError]
periodViolation ctx d = case findPeriodOfDay ctx d of
    NoFiscalYear -> [AppliedOutsideFiscalYears d]
    InPeriod p Closed -> [AppliedInClosedPeriod p]
    InPeriod _ Open -> []
