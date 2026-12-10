module Application.Command.Reporting.ApproveReportSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Reporting.ApproveReport
import Application.Command.Reporting.FinalizeReport
import Application.Port.Reporting.ApproveReport
import Application.Port.Reporting.FinalizeReport
import Application.Port.Resolve.Reference (resolveReport)
import Domain.Book (bookReports)
import Domain.Reporting hiding (approveReport, issueReport)
import Support.AppFixtures


spec :: Spec
spec = it "RV2 FR-RPT-019 records the stage through the application command" $ do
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
        reports = bookReports (committedState approved)
    case resolveReport reports ref of
        Right i -> (approvedOn =<< findReport i reports) `shouldBe` Just date
        Left err -> expectationFailure (show err)
