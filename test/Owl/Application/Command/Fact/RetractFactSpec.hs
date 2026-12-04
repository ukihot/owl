-- | 経済的事実の取下げ（FR-EVT-008）。
module Owl.Application.Command.Fact.RetractFactSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.RetractFact
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Fact.RetractFact
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact


spec :: Spec
spec = describe "retractFact" $ do
    it "FR-EVT-008 retracts a fact with the reason and reports the decisions that lost their basis" $ do
        s <- bookCreated
        p <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            earlier = committedState p
        fact <- expectResolved (resolveFact (bookFacts earlier) (responseFact (committedResponse p)))
        decision <-
            expectResolved (resolveDecision (bookDecisions earlier) (responseDecision (committedResponse p)))
        c <-
            expectCommitted
                ( retractFact
                    (envOn 3)
                    earlier
                    (RetractFactRequest Nothing (responseFact (committedResponse p)) "誤って記録")
                )
        let
            later = committedState c
        (Fact.factStatus <$> Fact.findFact fact (bookFacts later)) `shouldSatisfy` \case Just (Fact.Retracted _ _) -> True; _ -> False
        responseRetractStaleDecisions (committedResponse c)
            `shouldBe` [displayDecisionIn (bookDecisions later) decision]
    it "rejects retracting an already retracted fact through the domain" $ do
        (s, i) <- recordedFact 2 Fact.AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                (retractFact (envOn 3) s (RetractFactRequest Nothing (displayFactIn (bookFacts s) i) "誤り"))
        let
            later = committedState c
        retractFact (envOn 4) later (RetractFactRequest Nothing (displayFactIn (bookFacts later) i) "誤り")
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, i) <- recordedFact 2 Fact.AsConfirmed =<< bookCreated
        requestErrors
            (retractFact (envOn 3) s (RetractFactRequest Nothing (displayFactIn (bookFacts s) i) ""))
            `shouldBe` [EmptyReason "reason"]
