module Owl.Application.Command.Reporting.ApproveReportSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reporting.ApproveReport
import Owl.Application.Command.Reporting.FinalizeReport
import Owl.Application.Port.Reporting.ApproveReport
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Resolve.Reference (resolveReport)
import Owl.Domain.Book (bookReports)
import Owl.Domain.Reporting hiding (approveReport, issueReport)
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
