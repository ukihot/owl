-- | 評価判断の提案（FR-CHG-002, FR-CHG-003, AC-069）。
module Owl.Application.Command.Assessment.ProposeAssessmentSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Owl.Application.Command.Assessment.ProposeAssessment
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Port.Assessment.ProposeAssessment
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input
import Owl.Application.Port.Resolve.Reference (displayAssessmentIn)
import Owl.Domain.Assessment
import Owl.Domain.Book (BookError (..), bookAssessments)
import Owl.Domain.Fact (KnownOn (..))
import Owl.Domain.Policy (StandardRef (..))
import Support.AppFixtures


spec :: Spec
spec = describe "proposeAssessment" $ do
    it
        "AC-069 FR-CHG-002 records the answers, the omitted known date and the frozen periods with the reason"
        $ do
            (s, i) <- proposedAssessment
            case findAssessment i (bookAssessments s) of
                Just a -> do
                    assessmentStatus a `shouldBe` Proposed
                    assessmentStandards a `shouldBe` [IAS8]
                    case assessmentContent a of
                        ErrorContent _ known existed _ reasonable conclusion periods -> do
                            known `shouldBe` DefaultedToRecordedDay (fromGregorian 2027 3 1)
                            existed `shouldSatisfy` \case Yes _ -> True; _ -> False
                            reasonable `shouldSatisfy` \case No _ -> True; _ -> False
                            conclusion `shouldBe` CurrentPeriodError
                            map closedBy periods `shouldBe` [Nothing]
                            map reportedIn periods `shouldBe` [[]]
                        other -> expectationFailure (show other)
                Nothing -> expectationFailure "assessment not recorded"
    it "E1 rejects an error conclusion when the information did not exist" $ do
        sc <- scenario
        let
            request = errorAssessment (scPurchase sc)
            contradicting = case asContent request of
                ErrorRequest subjects known _ obtainable reasonable conclusion ->
                    request
                        { asContent = ErrorRequest subjects known (NoBecause "後から判明") obtainable reasonable conclusion
                        }
                other -> request {asContent = other}
        proposeAssessment (envOn 4) (scState sc) (ProposeAssessmentRequest contradicting)
            `shouldBe` Left (Rejected [BookAssessmentError InformationDidNotExist])
    it "E2 rejects a prior period error when no report of the period has been approved" $ do
        sc <- scenario
        let
            request = errorAssessment (scPurchase sc)
            prior = case asContent request of
                ErrorRequest subjects known a b c _ -> request {asContent = ErrorRequest subjects known a b c PriorPeriodError}
                other -> request {asContent = other}
        proposeAssessment (envOn 4) (scState sc) (ProposeAssessmentRequest prior)
            `shouldBe` Left (Rejected [BookAssessmentError ConflictsWithReportStage])
    it "M1 rejects a materiality judgement of an unconfirmed error assessment" $ do
        (s, i) <- proposedAssessment
        let
            ref = displayAssessmentIn (bookAssessments s) i
        proposeAssessment
            (envOn 5)
            s
            ( ProposeAssessmentRequest
                (AssessmentRequest (MaterialityRequest (ref :| []) [] [] [] NotMaterial) "金額が小さい" [IAS8])
            )
            `shouldBe` Left (Rejected [BookAssessmentError (InvalidErrorAssessment i)])
    it "rejects empty reasons and unknown subjects before reaching the domain" $ do
        sc <- scenario
        let
            request = (errorAssessment "JE-ffffffff") {asReason = ""}
        requestErrors (proposeAssessment (envOn 4) (scState sc) (ProposeAssessmentRequest request))
            `shouldBe` [UnknownReference "JE-ffffffff", EmptyReason "reason"]
