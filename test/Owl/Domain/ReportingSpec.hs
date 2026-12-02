module Owl.Domain.ReportingSpec (spec) where

import Data.Time.Calendar (Day)
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll)

import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Reporting
import Owl.Domain.Shared.ContentHash (parseContentHash)
import Owl.Domain.Shared.DateRange (mkDateRange)
import Owl.Domain.Shared.Id (LineId (..))
import Owl.Domain.Shared.Money (minor)
import Support.Fixtures
import Support.LedgerFixtures (ctxOpen, draft, eid, fy2027, givenWith, line, posted)

import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Period.FiscalYear qualified as FY


closeDate :: Day
closeDate = day 2027 2 28


snapshot :: J.LedgerState -> ReportContext
snapshot ledger = ReportContext stdChart ledger fy2027 (mkId 1101) []


specFor :: ReportKind -> ReportRange -> ReportBasis -> ReportSpec
specFor kind range basis = ReportSpec kind range basis (mkId 1101) 1


sampleLedger :: Integer -> J.LedgerState
sampleLedger amount =
    givenWith unrestricted $
        posted (eid 111) (draft (day 2026 12 16) "前年度売上" [line bank Debit 1000, line sales Credit 1000])
            <> posted (eid 112) (draft (day 2027 2 6) "当期売上" [line bank Debit amount, line sales Credit amount])
            <> posted (eid 113) (draft (day 2027 2 12) "当期費用" [line supplies Debit 150, line bank Credit 150])
            <> [J.CreateDraft (eid 114) (draft (day 2027 2 20) "下書き" [line bank Debit 80, line sales Credit 80])]
    where
        unrestricted = ctxOpen {J.findPeriodOf = const (FY.InPeriod (FY.PeriodId "2027-02") FY.Open)}


spec :: Spec
spec = do
    describe "FR-RPT-003 FR-RPT-004 FR-RPT-005 FR-RPT-012 FR-TRC-021 P-09" $ do
        it "calculates the balance sheet with prior and current earnings and traceable signed contributions" $ do
            let
                context = snapshot (sampleLedger 500)
            case report context (specFor BalanceSheet (AsOfDay closeDate) PostedOnly) of
                Left err -> expectationFailure (show err)
                Right statement -> do
                    let
                        figures = statementFigures statement
                    map (minor . figureAmount) figures `shouldBe` [1350, 0, 1350]
                    let
                        equity = [child | figure <- figures, figureKey figure == "account:3", child <- figureChildren figure]
                    let
                        retained = [f | f <- equity, figureKey f == "retained-earnings"]
                    map figureContributions retained `shouldBe` [[(LineId (eid 111) 2, yen 1000)]]
                    let
                        profit = [f | f <- equity, figureKey f == "current-profit"]
                    map figureAmount profit `shouldBe` [yen 350]
        it "labels draft-inclusive trials and preserves debit and credit totals" $
            case report (snapshot (sampleLedger 500)) (specFor TrialBalance (AsOfDay closeDate) IncludingDrafts) of
                Left err -> expectationFailure (show err)
                Right statement -> do
                    statementStatus statement `shouldBe` IncludesDrafts
                    let
                        figures = statementFigures statement
                    sum (map (minor . figureDebit) figures) `shouldBe` 1730
                    sum (map (minor . figureCredit) figures) `shouldBe` 1730
        it "computes income only within the requested dates" $
            case mkDateRange (day 2027 2 1) closeDate of
                Nothing -> expectationFailure "invalid range"
                Just range ->
                    fmap
                        (map (minor . figureAmount) . statementFigures)
                        (report (snapshot (sampleLedger 500)) (specFor IncomeStatement (During range) PostedOnly))
                        `shouldBe` Right [500, 150, 350]
        it "keeps the balance sheet equation for both profits and losses" $
            checkCoverage $
                forAll (chooseInteger (1, 299)) $ \amount ->
                    cover 40 (amount >= 150) "non-negative outcome" $
                        cover 40 (amount < 150) "loss" $
                            case report (snapshot (sampleLedger amount)) (specFor BalanceSheet (AsOfDay closeDate) PostedOnly) of
                                Right statement -> case map figureAmount (statementFigures statement) of
                                    [assets, liabilities, equity] -> minor assets == minor liabilities + minor equity
                                    _ -> False
                                Left _ -> False
    describe "FR-RPT-016 FR-RPT-017 確定報告と再現" $ do
        it "preserves the snapshot and digest and returns the existing report for a repeated specification" $ do
            let
                context = snapshot (sampleLedger 500)
            let
                specification = specFor BalanceSheet (AsOfDay closeDate) PostedOnly
            let
                i = mkId 1110
            case finalize context i specification emptyReports of
                Right (NewReport event@(ReportFinalized saved)) -> do
                    let
                        stored = applyEvent emptyReports event
                    findReport i stored `shouldBe` Just saved
                    parseContentHash "bb817cf583be60663437c9f00b416cfebc229fad7acf6e5340b759d68fa559b8"
                        `shouldBe` Just (finalizedDigest saved)
                    statementStatus (finalizedStatement saved) `shouldBe` Final
                    finalize context (mkId 1111) specification stored `shouldBe` Right (ExistingReport i)
                    verifyReport context saved `shouldBe` Right Reproduced
                    verifyReport (snapshot (sampleLedger 501)) saved `shouldBe` Right FiguresDiffer
                result -> expectationFailure ("expected finalized report: " <> show result)
        it "rejects draft inclusions and a different base transaction" $ do
            let
                context = snapshot (sampleLedger 500)
            finalize context (mkId 1110) (specFor TrialBalance (AsOfDay closeDate) IncludingDrafts) emptyReports
                `shouldBe` Left ReportContainsDrafts
            finalize
                context
                (mkId 1110)
                (ReportSpec TrialBalance (AsOfDay closeDate) PostedOnly (mkId 999) 1)
                emptyReports
                `shouldBe` Left ReportBasisMismatch
