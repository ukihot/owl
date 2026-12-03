-- | 会計年度・会計期間（設計書 6.2）。期間の締め状態は Closing が持ち、ここでは受け取るだけ（PR2）。
module Owl.Domain.Period.FiscalYear
    ( FiscalYearId (..)
    , PeriodId (..)
    , Period
    , periodId
    , periodStart
    , periodEnd
    , FiscalYear
    , fiscalYearId
    , yearStart
    , yearEnd
    , periods
    , FiscalYearState
    , emptyYears
    , PeriodCommand (..)
    , PeriodEvent (..)
    , PeriodError (..)
    , PeriodStatus (..)
    , PeriodLookupResult (..)
    , decide
    , applyEvent
    , findPeriod
    , findFirstDay
    , fiscalYears
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, fromGregorian, gregorianMonthLength, toGregorian)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Set qualified as Set
import Data.Text qualified as T

import Owl.Domain.Shared.Validation


newtype FiscalYearId = FiscalYearId Text
    deriving stock (Data, Eq, Generic, Ord, Show)


newtype PeriodId = PeriodId Text
    deriving stock (Data, Eq, Generic, Ord, Show)


data Period = Period {periodId :: PeriodId, periodStart :: Day, periodEnd :: Day}
    deriving stock (Data, Eq, Generic, Show)


data FiscalYear = FiscalYear
    { fiscalYearId :: FiscalYearId
    , yearStart :: Day
    , yearEnd :: Day
    , periods :: NonEmpty Period
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 開始日の昇順。
newtype FiscalYearState = FiscalYearState [FiscalYear]
    deriving stock (Data, Eq, Generic, Show)


data PeriodCommand = AddFiscalYear Day Day
    deriving stock (Data, Eq, Generic, Show)


newtype PeriodEvent = FiscalYearAdded FiscalYear
    deriving stock (Data, Eq, Generic, Show)


data PeriodError
    = StartNotMonthStart
    | EndNotMonthEnd
    | EndBeforeStart
    | LongerThanTwelveMonths
    | Overlaps FiscalYearId
    | NotContiguous
    deriving stock (Data, Eq, Generic, Show)


data PeriodStatus = Open | Closed
    deriving stock (Data, Eq, Generic, Show)


data PeriodLookupResult = NoFiscalYear | InPeriod PeriodId PeriodStatus
    deriving stock (Data, Eq, Generic, Show)


emptyYears :: FiscalYearState
emptyYears = FiscalYearState []


decide :: PeriodCommand -> FiscalYearState -> Either [PeriodError] PeriodEvent
decide (AddFiscalYear s e) (FiscalYearState ys) =
    toEither $
        FiscalYearAdded (build s e)
            <$ ( check (sd == 1) StartNotMonthStart
                    *> check (ed == gregorianMonthLength ey em) EndNotMonthEnd
                    *> check (e >= s) EndBeforeStart
                    *> check (e < s || monthIndex e - monthIndex s < 12) LongerThanTwelveMonths
                    *> traverse_ (\y -> check False (Overlaps (fiscalYearId y))) overlapping
                    *> check (e < s || not (null overlapping) || contiguous) NotContiguous
               )
    where
        (_, _, sd) = toGregorian s
        (ey, em, ed) = toGregorian e
        overlapping = [y | e >= s, y <- ys, s <= yearEnd y, e >= yearStart y]
        contiguous = case (ys, reverse ys) of
            (firstY : _, lastY : _) -> addDays 1 (yearEnd lastY) == s || addDays 1 e == yearStart firstY
            _ -> True


monthIndex :: Day -> Integer
monthIndex d = let (y, m, _) = toGregorian d in y * 12 + fromIntegral m


build :: Day -> Day -> FiscalYear
build s e =
    FiscalYear
        { fiscalYearId = FiscalYearId ("FY" <> yyyy s <> (if month s == 1 then "" else "-" <> mm s))
        , yearStart = s
        , yearEnd = e
        , periods = first :| following first
        }
    where
        first = makePeriod s
        following previous
            | start > e = []
            | otherwise = let next = makePeriod start in next : following next
            where
                start = addDays 1 (periodEnd previous)
        makePeriod d = Period (PeriodId (yyyy d <> "-" <> mm d)) d (fromGregorian y m (gregorianMonthLength y m))
            where
                (y, m, _) = toGregorian d
        month d = let (_, m, _) = toGregorian d in m
        yyyy d = let (y, _, _) = toGregorian d in T.pack (show y)
        mm d = T.justifyRight 2 '0' (T.pack (show (month d)))


applyEvent :: FiscalYearState -> PeriodEvent -> FiscalYearState
applyEvent (FiscalYearState ys) (FiscalYearAdded y) = FiscalYearState (sortOn yearStart (y : ys))


-- | 日付が属する期間と、その締め状態（J5）。
findPeriod :: Set PeriodId -> Day -> FiscalYearState -> PeriodLookupResult
findPeriod closed d (FiscalYearState ys) =
    case [p | y <- ys, p <- NE.toList (periods y), periodStart p <= d, d <= periodEnd p] of
        p : _ -> InPeriod (periodId p) (if Set.member (periodId p) closed then Closed else Open)
        [] -> NoFiscalYear


findFirstDay :: FiscalYearState -> Maybe Day
findFirstDay (FiscalYearState ys) = case ys of
    y : _ -> Just (yearStart y)
    [] -> Nothing


fiscalYears :: FiscalYearState -> [FiscalYear]
fiscalYears (FiscalYearState ys) = ys
