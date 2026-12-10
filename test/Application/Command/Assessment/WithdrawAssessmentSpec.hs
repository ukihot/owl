-- | 提案中の評価判断の取下げ。
module Application.Command.Assessment.WithdrawAssessmentSpec (spec) where

import Test.Hspec

import Application.Command.Assessment.WithdrawAssessment
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Port.Assessment.WithdrawAssessment
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Assessment
import Domain.Book (BookError (..), bookAssessments)
import Support.AppFixtures
import Support.Fixtures (reason)


spec :: Spec
spec = describe "withdrawAssessment" $ do
    it "keeps the withdrawn proposal with its reason" $ do
        (s, i) <- proposedAssessment
        c <-
            expectCommitted
                ( withdrawAssessment
                    (envOn 5)
                    s
                    (WithdrawAssessmentRequest (displayAssessmentIn (bookAssessments s) i) "評価のやり直し")
                )
        (assessmentStatus <$> findAssessment i (bookAssessments (committedState c)))
            `shouldBe` Just (Withdrawn (reason "評価のやり直し"))
    it "rejects withdrawing a confirmed assessment and an empty reason" $ do
        (s, i) <- confirmedAssessment
        let
            ref = displayAssessmentIn (bookAssessments s) i
        withdrawAssessment (envOn 6) s (WithdrawAssessmentRequest ref "取下げ")
            `shouldBe` Left (Rejected [BookAssessmentError (WrongAssessmentStatus i)])
        requestErrors (withdrawAssessment (envOn 6) s (WithdrawAssessmentRequest ref ""))
            `shouldBe` [EmptyReason "reason"]
