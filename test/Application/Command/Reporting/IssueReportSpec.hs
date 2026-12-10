module Application.Command.Reporting.IssueReportSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Reporting.ApproveReport
import Application.Command.Reporting.FinalizeReport
import Application.Command.Reporting.IssueReport
import Application.Port.Reporting.ApproveReport
import Application.Port.Reporting.FinalizeReport
import Application.Port.Reporting.IssueReport
import Application.Port.Resolve.Reference (resolveReport)
import Domain.Book (bookReports)
import Domain.Reporting hiding (approveReport, issueReport)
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
