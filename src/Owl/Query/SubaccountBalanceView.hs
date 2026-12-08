{- | 補助科目別残高（FR-MST-003, A10, MS6、設計書 6.23.7）。

指定した会計日までの確定した明細から、補助科目ごとと「補助科目なし」の残高を導出し、
科目全体の残高と照合する。残高は保存せず、根拠として明細の識別子を示す。
-}
module Owl.Query.SubaccountBalanceView
    ( SubaccountBalanceView (..)
    , SubaccountBalance (..)
    , subaccountBalanceView
    )
where

import Data.List (sort)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account (AccountId, ChartState, SubaccountId, findAccount, subaccountsOf)
import Owl.Domain.Ledger.Journal
    ( LedgerState
    , accountingDate
    , entryId
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineNo
    , lineSubaccount
    , signedAmount
    )
import Owl.Domain.Shared.Id (LineId (..))


data SubaccountBalanceView = SubaccountBalanceView
    { balanceAccount :: AccountId
    , balanceAsOf :: Day
    , balanceRows :: [SubaccountBalance]
    -- ^ 補助科目なし（あれば）に続き、補助科目の識別子の順。取引のない補助科目も零で示す。
    , balanceAccountTotal :: Integer
    -- ^ 科目全体の残高（借方を正とする）。
    , balanceReconciled :: Bool
    -- ^ 行の合計が科目全体の残高と一致するか。
    }
    deriving stock (Eq, Show)


data SubaccountBalance = SubaccountBalance
    { balanceSubaccount :: Maybe SubaccountId
    -- ^ 'Nothing' は補助科目なし。
    , balanceAmount :: Integer
    , balanceLines :: [LineId]
    }
    deriving stock (Eq, Show)


subaccountBalanceView :: ChartState -> LedgerState -> AccountId -> Day -> SubaccountBalanceView
subaccountBalanceView chart ledger account asOf =
    SubaccountBalanceView account asOf rows total (sum (map balanceAmount rows) == total)
    where
        scoped =
            [ (lineSubaccount l, [(signedAmount l, LineId (entryId e) (lineNo l))])
            | e <- findPostedEntries ledger
            , accountingDate e <= asOf
            , l <- journalLines e
            , lineAccount l == account
            ]
        known =
            Map.fromList [(Just s, []) | s <- maybe [] (Map.keys . subaccountsOf) (findAccount account chart)]
        grouped = Map.unionWith (<>) (Map.fromListWith (<>) scoped) known
        rows = [SubaccountBalance k (sum (map fst xs)) (sort (map snd xs)) | (k, xs) <- Map.toList grouped]
        total = sum [n | (_, xs) <- scoped, (n, _) <- xs]
