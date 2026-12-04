-- | 評価判断の確定と、確定した誤謬の評価に基づく重要性の判断（FR-CHG-003, AC-069）。
module Owl.Application.Command.Assessment.ConfirmAssessmentSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Command.Assessment.ConfirmAssessment
import Owl.Application.Command.Assessment.ProposeAssessment
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Command.Reporting.ApproveReport (approveReport)
import Owl.Application.Command.Reporting.FinalizeReport (finalizeReport)
import Owl.Application.Port.Assessment.ConfirmAssessment
import Owl.Application.Port.Assessment.ProposeAssessment
import Owl.Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Resolve.Input
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Assessment
import Owl.Domain.Book (BookError (..), bookAssessments, bookLedger, checkBook, emptyCheckInputs)
import Owl.Domain.Policy (StandardRef (..))
import Owl.Domain.Reporting (ReportBasis (..), ReportKind (..))
import Owl.Domain.Shared.Check (Finding (..), checkFindings, checkId)
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures


spec :: Spec
spec = describe "confirmAssessment" $ do
    it "FR-CHG-002 confirms a proposal once" $ do
        (s, i) <- confirmedAssessment
        (assessmentStatus <$> findAssessment i (bookAssessments s)) `shouldBe` Just Confirmed
        isConfirmedError (bookAssessments s) i `shouldBe` True
        confirmAssessment (envOn 6) s (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) i))
            `shouldBe` Left (Rejected [BookAssessmentError (WrongAssessmentStatus i)])
    it
        "AC-069 FR-CHG-003 records a materiality judgement with measures and factors considered but absent"
        $ do
            (s, i) <- confirmedAssessment
            let
                factors = [QualitativeFactor Fraud False "不正の兆候なし", QualitativeFactor TurnsProfitIntoLoss False "損益は逆転しない"]
                request =
                    AssessmentRequest
                        ( MaterialityRequest
                            (displayAssessmentIn (bookAssessments s) i :| [])
                            []
                            [MeasureRequest "誤謬の金額" 10000 "税引前利益" 3000000]
                            factors
                            NotMaterial
                        )
                        "金額・性質とも重要でない"
                        [IAS1, IAS8]
            proposal <- expectCommitted (proposeAssessment (envOn 6) s (ProposeAssessmentRequest request))
            let
                later = committedState proposal
            m <-
                expectResolved
                    (resolveAssessment (bookAssessments later) (responseProposedAssessment (committedResponse proposal)))
            confirmed <-
                expectCommitted
                    ( confirmAssessment
                        (envOn 7)
                        later
                        (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments later) m))
                    )
            case assessmentContent <$> findAssessment m (bookAssessments (committedState confirmed)) of
                Just (MaterialityContent targets [] [measure] recorded conclusion) -> do
                    targets `shouldBe` (i :| [])
                    measure `shouldBe` Measure "誤謬の金額" (Money JPY 10000) "税引前利益" (Money JPY 3000000)
                    measureRatio measure `shouldBe` Just (1 / 300)
                    recorded `shouldBe` factors
                    conclusion `shouldBe` NotMaterial
                other -> expectationFailure (show other)
    it
        "E2 CHK-CHG-02 FR-CHG-004 warns about a prior period error of an approved report without a materiality judgement"
        $ do
            sc <- scenario
            purchaseEntry <- expectResolved (resolveEntry (bookLedger (scState sc)) (scPurchase sc))
            let
                date = read "2027-02-28"
            frozen <-
                expectCommitted
                    ( finalizeReport
                        (envOn 4)
                        (scState sc)
                        (FinalizeReportRequest TrialBalance (AsOf date) PostedOnly Nothing [] Nothing)
                    )
            approved <-
                expectCommitted
                    ( approveReport
                        (envOn 5)
                        (committedState frozen)
                        (ApproveReportRequest (responseReport (committedResponse frozen)) date)
                    )
            let
                s = committedState approved
                request = errorAssessment (displayEntryIn (bookLedger s) purchaseEntry)
                prior = case asContent request of
                    ErrorRequest subjects known a b c _ -> request {asContent = ErrorRequest subjects known a b c PriorPeriodError}
                    other -> request {asContent = other}
            proposal <- expectCommitted (proposeAssessment (envOn 6) s (ProposeAssessmentRequest prior))
            let
                later = committedState proposal
            i <-
                expectResolved
                    (resolveAssessment (bookAssessments later) (responseProposedAssessment (committedResponse proposal)))
            confirmed <-
                expectCommitted
                    ( confirmAssessment
                        (envOn 7)
                        later
                        (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments later) i))
                    )
            [ checkFindings r
              | r <- checkBook emptyCheckInputs (committedState confirmed)
              , checkId r == "CHK-CHG-02"
              ]
                `shouldBe` [[Finding [RefAssessment i]]]
