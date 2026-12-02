-- | 提案中の会計判断の取下げ。
module Owl.Application.Command.Decision.WithdrawProposalSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Decision.ConfirmDecision (confirmDecision)
import Owl.Application.Command.Decision.WithdrawProposal
import Owl.Application.Command.Env
import Owl.Application.Port.Decision.ConfirmDecision (ConfirmDecisionRequest (..))
import Owl.Application.Port.Decision.WithdrawProposal
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (JournalRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Decision qualified as Decision


spec :: Spec
spec = describe "withdrawProposal" $ do
    it "withdraws a proposal with the reason and keeps the proposal" $ do
        (s, _, d) <- proposed
        c <-
            expectCommitted
                (withdrawProposal (envOn 4) s (WithdrawProposalRequest (displayDecisionIn (bookDecisions s) d) "見送り"))
        (Decision.decisionStatus <$> Decision.findDecision d (bookDecisions (committedState c)))
            `shouldSatisfy` \case Just (Decision.Withdrawn _) -> True; _ -> False
    it "rejects withdrawing a confirmed decision through the domain" $ do
        (s, _, d) <- proposed
        c <-
            expectCommitted
                ( confirmDecision
                    (envOn 4)
                    s
                    (ConfirmDecisionRequest (displayDecisionIn (bookDecisions s) d) (Just (JournalRequest "機材" False)))
                )
        let
            later = committedState c
        withdrawProposal
            (envOn 5)
            later
            (WithdrawProposalRequest (displayDecisionIn (bookDecisions later) d) "見送り")
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, _, d) <- proposed
        requestErrors
            (withdrawProposal (envOn 4) s (WithdrawProposalRequest (displayDecisionIn (bookDecisions s) d) ""))
            `shouldBe` [EmptyReason "reason"]
