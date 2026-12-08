module Owl.Domain.Period.FiscalYearSpec (spec) where

import Data.Time.Calendar (addDays, fromGregorian, gregorianMonthLength, toGregorian)
import Test.Hspec
import Test.QuickCheck

import Data.List.NonEmpty qualified as NE
import Data.Set qualified as Set

import Owl.Domain.Period.FiscalYear
import Support.Fixtures


fy2027 :: PeriodCommand
fy2027 = AddFiscalYear (day 2027 1 1) (day 2027 12 31)


yearsFrom :: [PeriodCommand] -> FiscalYearState
yearsFrom = foldl' step emptyYears
    where
        step s c = either (error . show) (applyEvent s) (decide c s)


spec :: Spec
spec = do
    describe "FR-PRD-001 FR-PRD-002 AddFiscalYear 正常系" $ do
        it "creates 12 monthly periods for a calendar year" $
            case decide fy2027 emptyYears of
                Right (FiscalYearAdded fy) -> do
                    fiscalYearId fy `shouldBe` FiscalYearId "FY2027"
                    map periodId (NE.toList (periods fy))
                        `shouldBe` map
                            PeriodId
                            [ "2027-01"
                            , "2027-02"
                            , "2027-03"
                            , "2027-04"
                            , "2027-05"
                            , "2027-06"
                            , "2027-07"
                            , "2027-08"
                            , "2027-09"
                            , "2027-10"
                            , "2027-11"
                            , "2027-12"
                            ]
                    (periodStart (NE.head (periods fy)), periodEnd (NE.last (periods fy)))
                        `shouldBe` (day 2027 1 1, day 2027 12 31)
                other -> expectationFailure (show other)
        it "handles February in a leap year" $
            case decide (AddFiscalYear (day 2028 1 1) (day 2028 12 31)) emptyYears of
                Right (FiscalYearAdded fy) -> periodEnd (NE.toList (periods fy) !! 1) `shouldBe` day 2028 2 29
                other -> expectationFailure (show other)
        it "accepts a non-calendar fiscal year (April to March)" $
            shouldAccept (decide (AddFiscalYear (day 2027 4 1) (day 2028 3 31)) emptyYears)
        it "accepts a short first year" $
            shouldAccept (decide (AddFiscalYear (day 2027 7 1) (day 2027 12 31)) emptyYears)
        it "accepts the next contiguous year" $
            shouldAccept (decide (AddFiscalYear (day 2028 1 1) (day 2028 12 31)) (yearsFrom [fy2027]))
        it "accepts a contiguous year before the first one" $
            shouldAccept (decide (AddFiscalYear (day 2026 1 1) (day 2026 12 31)) (yearsFrom [fy2027]))

    describe "FR-PRD-004 AddFiscalYear 異常系" $ do
        let
            rej c s e = decide c s `shouldRejectWith` e
        it "rejects a start that is not the first day of a month" $
            rej (AddFiscalYear (day 2027 1 2) (day 2027 12 31)) emptyYears StartNotMonthStart
        it "rejects an end that is not the last day of a month" $
            rej (AddFiscalYear (day 2027 1 1) (day 2027 12 30)) emptyYears EndNotMonthEnd
        it "rejects end before start" $
            rej (AddFiscalYear (day 2027 12 1) (day 2027 1 31)) emptyYears EndBeforeStart
        it "rejects more than 12 months" $
            rej (AddFiscalYear (day 2027 1 1) (day 2028 1 31)) emptyYears LongerThanTwelveMonths
        it "rejects an overlapping year" $
            rej
                (AddFiscalYear (day 2027 6 1) (day 2028 5 31))
                (yearsFrom [fy2027])
                (Overlaps (FiscalYearId "FY2027"))
        it "rejects the same year twice" $
            rej fy2027 (yearsFrom [fy2027]) (Overlaps (FiscalYearId "FY2027"))
        it "rejects a gap after the last year" $
            rej (AddFiscalYear (day 2028 2 1) (day 2029 1 31)) (yearsFrom [fy2027]) NotContiguous
        it "rejects a gap before the first year" $
            rej (AddFiscalYear (day 2025 1 1) (day 2025 12 31)) (yearsFrom [fy2027]) NotContiguous
        it "names a non-January year with its start month so ids never collide" $
            case decide
                (AddFiscalYear (day 2027 4 1) (day 2028 3 31))
                (yearsFrom [AddFiscalYear (day 2027 1 1) (day 2027 3 31)]) of
                Right (FiscalYearAdded fy) -> fiscalYearId fy `shouldBe` FiscalYearId "FY2027-04"
                other -> expectationFailure (show other)
        it "reports every violation at once" $
            decide (AddFiscalYear (day 2027 1 2) (day 2026 12 30)) emptyYears
                `shouldBe` Left [StartNotMonthStart, EndNotMonthEnd, EndBeforeStart]

    describe "PR3 J5 findPeriod" $ do
        let
            ys = yearsFrom [fy2027]
        it "finds the open period of a date" $
            findPeriod Set.empty (day 2027 2 28) ys `shouldBe` InPeriod (PeriodId "2027-02") Open
        it "reports a closed period" $
            findPeriod (Set.fromList [PeriodId "2027-02"]) (day 2027 2 1) ys
                `shouldBe` InPeriod (PeriodId "2027-02") Closed
        it "reports a date outside every fiscal year" $
            findPeriod Set.empty (day 2028 1 1) ys `shouldBe` NoFiscalYear
        it "reports a date before the first fiscal year" $
            findPeriod Set.empty (day 2026 12 31) ys `shouldBe` NoFiscalYear
        it "findFirstDay is the start of the earliest year" $ findFirstDay ys `shouldBe` Just (day 2027 1 1)
        it "findFirstDay of no years is Nothing" $ findFirstDay emptyYears `shouldBe` Nothing

    describe "FR-PRD-002 期間は会計年度を重複も隙間もなく分割する" $ do
        let
            anyYear = do
                y <- chooseInteger (2000, 2100)
                m <- chooseInt (1, 12)
                k <- chooseInt (1, 12)
                let
                    s = fromGregorian y m 1
                    lastMonthStart = iterate (\d -> addDays (fromIntegral (monthLen d)) d) s !! (k - 1)
                    e = addDays (fromIntegral (monthLen lastMonthStart) - 1) lastMonthStart
                pure (s, e, k)
            monthLen d = let (y, m, _) = toGregorian d in gregorianMonthLength y m
        it "property: periods are contiguous, cover the year exactly, and number k months" $
            property $
                forAll anyYear $ \(s, e, k) -> case decide (AddFiscalYear s e) emptyYears of
                    Left es -> counterexample (show es) False
                    Right (FiscalYearAdded fy) ->
                        let
                            ps = NE.toList (periods fy)
                        in
                            length ps === k
                                .&&. periodStart (NE.head (periods fy)) === s
                                .&&. periodEnd (NE.last (periods fy)) === e
                                .&&. conjoin [addDays 1 (periodEnd a) === periodStart b | (a, b) <- zip ps (drop 1 ps)]
        it "property: every day in the year resolves to the period that contains it; others to NoFiscalYear" $
            property $
                forAll anyYear $ \(s, e, _) -> forAll (chooseInteger (-40, 400)) $ \off ->
                    let
                        ys = yearsFrom [AddFiscalYear s e]
                        d = addDays off s
                    in
                        case findPeriod Set.empty d ys of
                            InPeriod _ Open -> property (s <= d && d <= e)
                            NoFiscalYear -> property (d < s || d > e)
                            other -> counterexample (show other) False
