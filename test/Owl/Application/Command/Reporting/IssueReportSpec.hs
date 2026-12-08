module Owl.Application.Command.Reporting.IssueReportSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reporting.ApproveReport
import Owl.Application.Command.Reporting.FinalizeReport
import Owl.Application.Command.Reporting.IssueReport
import Owl.Application.Port.Reporting.ApproveReport
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Reporting.IssueReport
import Owl.Application.Port.Resolve.Reference (resolveReport)
import Owl.Domain.Book (bookReports)
import Owl.Domain.Reporting hiding (approveReport, issueReport)
import Support.AppFixtures


spec :: Spec
spec = it "AC-070 RV3 FR-RPT-020 records the stage through the application command" $ do
    sc <- scenario
    let
        date = read "2027-02-28"
    frozen <-
        expectCommitted
            ( finalizeReport
                (envOn 4)
                (scState sc)
                (FinalizeReportRequest TrialBalance (AsOf date) PostedOnly Nothing [] Nothing)
            )
    let
        ref = responseReport (committedResponse frozen)
    approved <-
        expectCommitted (approveReport (envOn 5) (committedState frozen) (ApproveReportRequest ref date))
    let
        delivery = Issuance date Submission "提出先" (Just "受付番号") Nothing
    issued <-
        expectCommitted (issueReport (envOn 6) (committedState approved) (IssueReportRequest ref delivery))
    let
        reports = bookReports (committedState issued)
    case resolveReport reports ref of
        Right i -> (issuances <$> findReport i reports) `shouldBe` Just [delivery]
        Left err -> expectationFailure (show err)
