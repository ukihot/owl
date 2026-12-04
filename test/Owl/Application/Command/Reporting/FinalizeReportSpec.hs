-- | 報告の確定（FR-RPT-016, FR-RPT-017）。
module Owl.Application.Command.Reporting.FinalizeReportSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reporting.FinalizeReport
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Reporting (ReportBasis (..), ReportKind (..))
import Support.AppFixtures

import Owl.Domain.Reporting qualified as Report


trialBalance :: FinalizeReportRequest
trialBalance = FinalizeReportRequest TrialBalance (AsOf (read "2027-02-28")) PostedOnly Nothing [] Nothing


spec :: Spec
spec = describe "finalizeReport" $ do
    it "FR-RPT-016 finalizes a report at the current transaction of the book" $ do
        sc <- scenario
        c <- expectCommitted (finalizeReport (envOn 4) (scState sc) trialBalance)
        let
            reports = bookReports (committedState c)
        (Report.finalizedSpec <$> lookupReport reports (responseReport (committedResponse c)))
            `shouldSatisfy` \case Just spec' -> Just (Report.reportAt spec') == bookHead (scState sc); Nothing -> False
    it "FR-RPT-017 finalizes a new report at the new transaction after the first finalization" $ do
        sc <- scenario
        c <- expectCommitted (finalizeReport (envOn 4) (scState sc) trialBalance)
        again <- expectCommitted (finalizeReport (envOn 5) (committedState c) trialBalance)
        responseReport (committedResponse again) `shouldNotBe` responseReport (committedResponse c)
    it "rejects finalizing a report that includes drafts through the domain" $ do
        sc <- scenario
        finalizeReport (envOn 4) (scState sc) trialBalance {frBasis = IncludingDrafts}
            `shouldSatisfy` isRejected
    it "rejects an invalid period before reaching the domain" $ do
        sc <- scenario
        requestErrors
            ( finalizeReport
                (envOn 4)
                (scState sc)
                trialBalance {frKind = IncomeStatement, frRange = Between (read "2027-03-01") (read "2027-02-01")}
            )
            `shouldBe` [InvalidDateRange (read "2027-03-01") (read "2027-02-01")]
    where
        lookupReport reports ref = case [r | r <- Report.allReports reports, displayReportIn reports (Report.finalizedId r) == ref] of
            [r] -> Just r
            _ -> Nothing
