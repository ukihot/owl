-- | 提案中の評価判断の取下げ。
module Owl.Application.Command.Assessment.WithdrawAssessmentSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Assessment.WithdrawAssessment
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Port.Assessment.WithdrawAssessment
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Assessment
import Owl.Domain.Book (BookError (..), bookAssessments)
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
