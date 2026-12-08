{-# LANGUAGE MultiWayIf #-}

-- | 交付済みの報告版の数値から、修正した版の数値を計算する（設計書 6.17.8）。台帳は使わない。
module Owl.Domain.Reporting.Amendment
    ( AmendContext (..)
    , restate
    , reclassify
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (find)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Book.Account (AccountId, AccountType (..), ChartState, Side (..))
import Owl.Domain.Decision (DecisionId, PeriodEffect (..))
import Owl.Domain.Period.FiscalYear (FiscalYearState)
import Owl.Domain.Reporting.Error
import Owl.Domain.Reporting.Statement
import Owl.Domain.Shared.DateRange (rangeEnd)
import Owl.Domain.Shared.Money (Currency (JPY), Money (..))

import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Period.FiscalYear qualified as Year


-- | 交付済みの版を修正するための材料（6.17.8）。台帳は使わない。
data AmendContext = AmendContext
    { amendChart :: ChartState
    -- ^ 現在の科目体系（影響額の科目の種類と、組替えの木）。
    , amendYears :: FiscalYearState
    , amendEffects :: [(DecisionId, PeriodEffect)]
    -- ^ 系譜が指す確定した判断の期間別影響額。
    }


{- | 期間別影響額を凍結した数値に加える。貸借対照表と時点の試算表は対象の年度までの累計、期間の報告はその年度の分。
損益の科目の影響は、貸借対照表では繰越利益（前年度まで）か当期純損益（同じ年度）に、損益計算書では当期純損益にも加える。
-}
restate :: AmendContext -> ReportSpec -> [Figure] -> Either ReportError [Figure]
restate context spec figures = do
    reportYear <-
        maybe
            (Left InvalidReportRange)
            Right
            (find (\y -> Year.yearStart y <= end && end <= Year.yearEnd y) years)
    let
        included (_, e) = case Map.lookup (effectYear e) yearIndex of
            Nothing -> False
            Just y -> case reportRange spec of
                AsOfDay _ -> Year.yearStart y <= end
                During _ -> Year.fiscalYearId y == Year.fiscalYearId reportYear
        effects = filter included (amendEffects context)
        unknown = nubOrd [effectAccount e | (_, e) <- effects, isNothing (typeOf (effectAccount e))]
        placed =
            Map.fromListWith
                (flip (<>))
                [ (line, [(decision, signed side (effectAmount e), effectAmount e)])
                | (decision, e) <- effects
                , Just kind <- [typeOf (effectAccount e)]
                , (line, side) <- placements (Year.fiscalYearId reportYear) e kind
                ]
        (restated, reached, _) = unzip3 (map (place placed) figures)
        missing = Map.keys (Map.withoutKeys placed (Set.fromList (concat reached)))
    if
        | not (null unknown) -> Left (ReportUnknownAccounts unknown)
        | not (null missing) -> Left (RestatedLinesMissing missing)
        | otherwise -> Right restated
    where
        chart = amendChart context
        years = Year.fiscalYears (amendYears context)
        yearIndex = Map.fromList [(Year.fiscalYearId y, y) | y <- years]
        end = case reportRange spec of
            AsOfDay day -> day
            During range -> rangeEnd range
        typeOf a = Account.accountType <$> Account.findAccount a chart
        placements reportYear e kind = case reportKind spec of
            TrialBalance -> [(AccountLine (effectAccount e), Debit)]
            BalanceSheet
                | kind `elem` [Income, Expense] ->
                    [ (DerivedLine (if effectYear e == reportYear then "current-profit" else "retained-earnings"), Credit)
                    ]
                | otherwise -> [(AccountLine (effectAccount e), elementSide kind)]
            IncomeStatement
                | kind `elem` [Income, Expense] ->
                    [(AccountLine (effectAccount e), elementSide kind), (DerivedLine "net-profit", Credit)]
                | otherwise -> []
        signed side value = if side == Debit then value else value {minor = negate (minor value)}


-- | 表示行に、その行と子孫の行に置いた影響額を加える。到達した表示行と、部分木に加えた影響額も返す。
place
    :: Map ReportLine [(DecisionId, Money, Money)]
    -> Figure
    -> (Figure, [ReportLine], [(DecisionId, Money, Money)])
place placed figure =
    ( figure
        { figureChildren = children
        , figureAmount = plus (figureAmount figure) [s | (_, s, _) <- added]
        , figureDebit = plus (figureDebit figure) [v | (_, _, v) <- added, minor v > 0]
        , figureCredit =
            plus (figureCredit figure) [v {minor = negate (minor v)} | (_, _, v) <- added, minor v < 0]
        , figureEffects = sort (figureEffects figure <> [(d, s) | (d, s, _) <- added])
        }
    , line : concat reached
    , added
    )
    where
        line = maybe (DerivedLine (figureKey figure)) AccountLine (figureAccount figure)
        (children, reached, below) = unzip3 (map (place placed) (figureChildren figure))
        added = Map.findWithDefault [] line placed <> concat below
        plus base values = base {minor = minor base + sum (map minor values)}


{- | 凍結した科目ごとの寄与と金額を、現在の科目体系の木で集計し直す。導出した行はそのまま残す。
科目の種類は変わらないので、表示行の符号も合計も変わらない。
-}
reclassify :: ChartState -> ReportKind -> [Figure] -> Either ReportError [Figure]
reclassify chart kind figures
    | not (null unknown) = Left (ReportUnknownAccounts unknown)
    | otherwise = Right (map (\root -> rebuild root (extrasFor root)) roots <> topDerived)
    where
        owns = Map.fromList (concatMap ownParts figures)
        unknown = [a | a <- Map.keys owns, isNothing (Account.findAccount a chart)]
        kinds = case kind of
            TrialBalance -> [Asset, Liability, Equity, Income, Expense]
            BalanceSheet -> [Asset, Liability, Equity]
            IncomeStatement -> [Income, Expense]
        roots =
            sortOn
                Account.code
                [ a
                | a <- Account.findAllAccounts chart
                , isNothing (Account.parent a)
                , Account.accountType a `elem` kinds
                ]
        childrenByParent =
            Map.fromListWith (<>) [(p, [a]) | a <- Account.findAllAccounts chart, Just p <- [Account.parent a]]
        topDerived = [f | f <- figures, isNothing (figureAccount f)]
        derivedChildren =
            take
                1
                [ cs
                | f <- figures
                , let
                    cs = [c | c <- figureChildren f, isNothing (figureAccount c)]
                , not (null cs)
                ]
        extrasFor root = if Account.accountType root == Equity then concat derivedChildren else []
        rebuild account extra =
            let
                own = Map.findWithDefault emptyFigure (Account.accountId account) owns
                children =
                    map
                        (`rebuild` [])
                        (sortOn Account.code (Map.findWithDefault [] (Account.accountId account) childrenByParent))
                        <> extra
            in
                own
                    { figureKey = "account:" <> Account.code account
                    , figureLabel = Account.name account
                    , figureAccount = Just (Account.accountId account)
                    , figureChildren = children
                    , figureAmount = total figureAmount own children
                    , figureDebit = total figureDebit own children
                    , figureCredit = total figureCredit own children
                    , figureContributions = sort (figureContributions own <> concatMap figureContributions children)
                    , figureEffects = sort (figureEffects own <> concatMap figureEffects children)
                    }
        total field own children = Money JPY (minor (field own) + sum (map (minor . field) children))
        emptyFigure = Figure "" "" (Money JPY 0) (Money JPY 0) (Money JPY 0) [] [] Nothing []


-- | 科目の行ごとの、子の行を除いた自分の分（金額・借方・貸方・寄与・影響額）。
ownParts :: Figure -> [(AccountId, Figure)]
ownParts figure =
    [ ( a
      , figure
            { figureChildren = []
            , figureAmount = less figureAmount
            , figureDebit = less figureDebit
            , figureCredit = less figureCredit
            , figureContributions = ownContributions
            , figureEffects = ownEffects
            }
      )
    | Just a <- [figureAccount figure]
    ]
        <> concatMap ownParts accountChildren
    where
        children = figureChildren figure
        accountChildren = [c | c <- children, isJust (figureAccount c)]
        less field = (field figure) {minor = minor (field figure) - sum (map (minor . field) children)}
        childLines = Set.fromList (map fst (concatMap figureContributions children))
        ownContributions = [c | c <- figureContributions figure, Set.notMember (fst c) childLines]
        ownEffects = multisetMinus (figureEffects figure) (concatMap figureEffects children)
        multisetMinus whole part =
            concatMap
                (\(x, n) -> replicate n x)
                (Map.toList (Map.unionWith (+) (count 1 whole) (count (-1) part)))
        count n xs = Map.fromListWith (+) [(x, n) | x <- xs]
