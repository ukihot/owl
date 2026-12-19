{- | 予算と実績の差異（設計書 6.24.5、FR-MGT-005）。

実績は確定仕訳（任意で下書きも）の明細を、勘定科目 × 期間（年月）×
分析軸の割当で集計する。差額は実績−予算、比率は差額／予算を
有理数で持ち、表示のときに一度だけ丸める。予算にないセルの実績も
予算0の行として漏らさない。
-}
module Query.BudgetVarianceView
    ( BudgetVarianceView (..)
    , BudgetVarianceRow (..)
    , budgetVarianceView
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (..))
import Domain.Ledger.JournalEntry
    ( LedgerState
    , accountingDate
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    )
import Domain.Management
    ( Budget
    , BudgetCellKey (..)
    , BudgetEdition (..)
    , ManagementState
    , budgetEditions
    , effectiveTags
    , findBudget
    )
import Domain.Management.Tags (BudgetId, periodKeyOfDay)
import Domain.Shared.Money (Currency (..), Money (..), toMoney)


data BudgetVarianceRow = BudgetVarianceRow {
    bvrCell :: BudgetCellKey
    , bvrBudget :: Money
    , bvrActual :: Money
    , bvrVariance :: Money
    , bvrRatio :: Maybe Rational
    -- ^ 差額／予算。予算が0なら 'Nothing'（比率を作らない）。
    }
    deriving stock (Eq, Show)


data BudgetVarianceView = BudgetVarianceView {
    bvvBudget :: BudgetId
    , bvvEditionLabel :: Text
    , bvvIncludesDrafts :: Bool
    , bvvRows :: [BudgetVarianceRow]
    }
    deriving stock (Eq, Show)


{- | 予算予実。版は 'Nothing' なら最新の版、'Just' n なら n 番目（0始まり）。
範囲外の版・存在しない予算は 'Nothing'。
-}
budgetVarianceView
    :: ManagementState
    -> LedgerState
    -> BudgetId
    -> Maybe Int
    -> Bool
    -> Maybe BudgetVarianceView
budgetVarianceView state ledger budgetId editionIndex includeDrafts = do
    budget <- findBudget budgetId state
    edition <- pickEdition budget editionIndex
    let
        actuals = actualByCell state ledger includeDrafts
        cells =
            Map.keys (beCells edition)
                <> [c | c <- Map.keys actuals, Map.notMember c (beCells edition)]
        rows =
            [ row edition actuals cell
            | cell <- cells
            ]
    pure
        BudgetVarianceView {
            bvvBudget = budgetId
            , bvvEditionLabel = beLabel edition
            , bvvIncludesDrafts = includeDrafts
            , bvvRows = rows
            }
    where
        pickEdition :: Budget -> Maybe Int -> Maybe BudgetEdition
        pickEdition budget = \case
            Nothing -> Just (lastEdition (budgetEditions budget))
            Just n
                | n < 0 -> Nothing
                | otherwise -> case drop n (editionList (budgetEditions budget)) of
                    e : _ -> Just e
                    [] -> Nothing
        editionList (e :| es) = e : es
        lastEdition editions = last (editionList editions)
        row edition actuals cell =
            let
                budgetAmount = maybe 0 minor (Map.lookup cell (beCells edition))
                actualAmount = Map.findWithDefault 0 cell actuals
                variance = actualAmount - budgetAmount
            in
                BudgetVarianceRow {
                    bvrCell = cell
                    , bvrBudget = Money JPY budgetAmount
                    , bvrActual = Money JPY actualAmount
                    , bvrVariance = Money JPY variance
                    , bvrRatio =
                        if budgetAmount == 0
                            then Nothing
                            else Just (fromInteger variance / fromInteger budgetAmount)
                    }


actualByCell
    :: ManagementState -> LedgerState -> Bool -> Map BudgetCellKey Integer
actualByCell state ledger includeDrafts =
    Map.fromListWith
        (+)
        [ ( BudgetCellKey
                (lineAccount line)
                (periodKeyOfDay (accountingDate entry))
                (effectiveTags state entry line)
          , signed line
          )
        | entry <-
            findPostedEntries ledger
                <> if includeDrafts then findDraftEntries ledger else []
        , line <- journalLines entry
        ]
    where
        signed line =
            let
                amount = minor (toMoney (lineAmount line))
            in
                case lineSide line of
                    Debit -> amount
                    Credit -> negate amount
