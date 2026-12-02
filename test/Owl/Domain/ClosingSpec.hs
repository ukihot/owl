module Owl.Domain.ClosingSpec (spec) where

import Control.Monad (foldM)
import Data.Foldable (toList)
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll)

import Data.Set qualified as Set

import Owl.Domain.Closing
import Owl.Domain.Shared.Id
import Support.Fixtures
import Support.LedgerFixtures (fy2027)

import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Period.FiscalYear qualified as FY
import Owl.Domain.Reporting qualified as Report
import Owl.Domain.Shared.Check qualified as Check


jan, feb :: FY.PeriodId
jan = FY.PeriodId "2027-01"
feb = FY.PeriodId "2027-02"


base :: [Check.CheckResult] -> ClosingContext
base checks =
    ClosingContext
        fy2027
        (Report.ReportContext stdChart J.emptyLedger fy2027 (mkId 1201) [])
        (const checks)
        (const [PolicyRef defaultPolicyId 1])


closeIdOf :: Int -> Id 'KClose
closeIdOf n = mkId (1210 + n)


reports :: Int -> CloseReportIds
reports n = CloseReportIds (mkId (1300 + 3 * n)) (mkId (1301 + 3 * n)) (mkId (1302 + 3 * n))


applyEffects
    :: (ClosingState, Report.ReportState) -> [ClosingEffect] -> (ClosingState, Report.ReportState)
applyEffects = foldl' $ \(closures, finalized) -> \case
    ClosingChanged event -> (applyEvent closures event, finalized)
    ClosingReport event -> (closures, Report.applyEvent finalized event)
    ClosingPeriod _ -> (closures, finalized)


withClose :: (ClosingState -> Report.ReportState -> Expectation) -> Expectation
withClose verify = case decide (base []) (ClosePeriod (closeIdOf 1) jan (reports 1) []) emptyClosings Report.emptyReports of
    Right effects -> uncurry verify (applyEffects (emptyClosings, Report.emptyReports) effects)
    Left err -> expectationFailure (show err)


spec :: Spec
spec = do
    describe "FR-CLS-011 FR-CLS-012 FR-CLS-015 FR-CLS-016 AC-044 AC-048" $ do
        it
            "rejects errors even with an acknowledgement, and returns all unacknowledged warnings and unchecked items"
            $ do
                let
                    blocking = Check.mkCheckResult "CHK-INT-01" Check.Error [Check.Finding []]
                let
                    warning = Check.mkCheckResult "CHK-EVD-03" Check.Warning [Check.Finding []]
                let
                    unchecked = Check.notChecked "CHK-EVD-04"
                decide
                    (base [blocking, warning])
                    (ClosePeriod (closeIdOf 1) jan (reports 1) [Ack "CHK-INT-01" why])
                    emptyClosings
                    Report.emptyReports
                    `shouldBe` Left [CloseBlocked [blocking]]
                decide
                    (base [warning, unchecked])
                    (ClosePeriod (closeIdOf 1) jan (reports 1) [])
                    emptyClosings
                    Report.emptyReports
                    `shouldBe` Left [Unacknowledged [warning, unchecked]]
        it "creates the period and all three reports atomically with checks, policy and acknowledgement" $ do
            let
                finding = Check.notChecked "CHK-EVD-04"
            let
                ack = Ack "CHK-EVD-04" (reason "証憑を別途保管")
            case decide
                (base [finding])
                (ClosePeriod (closeIdOf 1) jan (reports 1) [ack])
                emptyClosings
                Report.emptyReports of
                Right effects@[ClosingChanged (PeriodClosed _), ClosingReport _, ClosingReport _, ClosingReport _] -> do
                    let
                        (closures, finalized) = applyEffects (emptyClosings, Report.emptyReports) effects
                    let
                        saved = findClose (closeIdOf 1) closures
                    closeChecks <$> saved `shouldBe` Just [finding]
                    closePolicies <$> saved `shouldBe` Just [PolicyRef defaultPolicyId 1]
                    closeAcknowledgements <$> saved `shouldBe` Just [ack]
                    fmap (map (\i -> Report.finalizedKind <$> Report.findReport i finalized) . closeReports) saved
                        `shouldBe` Just [Just Report.TrialBalance, Just Report.BalanceSheet, Just Report.IncomeStatement]
                result -> expectationFailure ("missing closing transaction events: " <> show result)
        it "does not allow skipping an open period or duplicate closing" $ do
            decide (base []) (ClosePeriod (closeIdOf 2) feb (reports 2) []) emptyClosings Report.emptyReports
                `shouldBe` Left [PreviousPeriodOpen jan]
            withClose $ \closures finalized ->
                decide (base []) (ClosePeriod (closeIdOf 2) jan (reports 2) []) closures finalized
                    `shouldBe` Left [AlreadyClosed (closeIdOf 1)]
        it "covers both acknowledgeable and blocking checks" $
            checkCoverage $
                forAll (elements [True, False]) $ \blocked ->
                    cover 40 blocked "error" $
                        cover 40 (not blocked) "warning" $
                            let
                                result =
                                    Check.mkCheckResult
                                        "CHK-EXAMPLE"
                                        (if blocked then Check.Error else Check.Warning)
                                        [Check.Finding []]
                            in
                                case decide
                                    (base [result])
                                    (ClosePeriod (closeIdOf 1) jan (reports 1) [Ack "CHK-EXAMPLE" why])
                                    emptyClosings
                                    Report.emptyReports of
                                    Right [ClosingChanged _, ClosingReport _, ClosingReport _, ClosingReport _] -> not blocked
                                    Left [CloseBlocked _] -> blocked
                                    _ -> False
    describe "CL1 CL2 CL3 FR-CLS-017 FR-CLS-018 DEC-023" $ do
        it
            "reopens only the latest month, preserves its reports and increments the sequence when closed again"
            $ withClose
            $ \closures finalized -> do
                case decide (base []) (ClosePeriod (closeIdOf 2) feb (reports 2) []) closures finalized of
                    Left err -> expectationFailure (show err)
                    Right february -> do
                        let
                            (first, results) = applyEffects (closures, finalized) february
                        decide (base []) (ReopenClose (closeIdOf 1) why) first results
                            `shouldBe` Left [LaterPeriodClosed (closeIdOf 2)]
                        case decide (base []) (ReopenClose (closeIdOf 2) (reason "追加資料")) first results of
                            Right reopened -> do
                                let
                                    (second, archivedReports) = applyEffects (first, results) reopened
                                closedPeriods second `shouldBe` Set.singleton jan
                                closeStatus <$> findClose (closeIdOf 2) second `shouldBe` Just (Reopened (reason "追加資料"))
                                case decide (base []) (ClosePeriod (closeIdOf 3) feb (reports 3) []) second archivedReports of
                                    Right closedAgain -> do
                                        let
                                            (third, finalReports) = applyEffects (second, archivedReports) closedAgain
                                        closeSequence <$> findClose (closeIdOf 3) third `shouldBe` Just 2
                                        finalReports `shouldBe` archivedReports
                                        closeReports <$> findClose (closeIdOf 3) third
                                            `shouldBe` (closeReports <$> findClose (closeIdOf 2) third)
                                    result -> expectationFailure (show result)
                            result -> expectationFailure (show result)
        it "closes a fully closed fiscal year, adds its successor and requires reopening the year first" $ do
            let
                periods = concatMap (toList . FY.periods) (FY.fiscalYears fy2027)
            let
                year = FY.FiscalYearId "FY2027"
            let
                sequenceSteps (state, finalized) (n, period) =
                    applyEffects (state, finalized)
                        <$> decide (base []) (ClosePeriod (closeIdOf n) (FY.periodId period) (reports n) []) state finalized
            decide (base []) (CloseYear (closeIdOf 20) year (reports 20) []) emptyClosings Report.emptyReports
                `shouldSatisfy` (\case Left [YearHasOpenPeriods _] -> True; _ -> False)
            case foldM sequenceSteps (emptyClosings, Report.emptyReports) (zip [1 ..] periods) of
                Left err -> expectationFailure (show err)
                Right (state, finalized) -> case decide (base []) (CloseYear (closeIdOf 20) year (reports 20) []) state finalized of
                    Right effects -> do
                        let
                            (sealed, savedReports) = applyEffects (state, finalized) effects
                        let
                            additions = [event | ClosingPeriod event <- effects]
                        fmap FY.yearStart (concatMap FY.fiscalYears [foldl' FY.applyEvent fy2027 additions])
                            `shouldBe` [day 2027 1 1, day 2028 1 1]
                        decide (base []) (ReopenClose (closeIdOf 12) why) sealed savedReports
                            `shouldBe` Left [FiscalYearStillClosed (closeIdOf 20)]
                    result -> expectationFailure (show result)
