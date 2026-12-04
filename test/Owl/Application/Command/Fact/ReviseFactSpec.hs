-- | 確定済みの経済的事実の改訂（FR-EVT-006, FR-COR-010）。
module Owl.Application.Command.Fact.ReviseFactSpec (spec) where

import Data.Foldable (toList)
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.ReviseFact
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Fact.ReviseFact
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Owl.Domain.Book
import Owl.Domain.Fact (InitialFactStatus (..))
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact


revised :: FactContentRequest
revised = purchaseContent {fcAmount = 110000}


spec :: Spec
spec = describe "reviseFact" $ do
    it "FR-EVT-006 adds a revision with the reason and keeps the earlier revision" $ do
        (s, i) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                ( reviseFact
                    (envOn 3)
                    s
                    (ReviseFactRequest Nothing (displayFactIn (bookFacts s) i) CorrectsRecord revised "請求額の訂正")
                )
        let
            fact = Fact.findFact i (bookFacts (committedState c))
            amounts = map (Fact.amount . Fact.revisionContent) . toList . Fact.factRevisions
        responseRevision (committedResponse c) `shouldBe` 2
        (amounts <$> fact) `shouldBe` Just [Money JPY 110000, Money JPY 100000]
        (Fact.revisionReason . Fact.currentRevision <$> fact) `shouldSatisfy` \case Just (Just _) -> True; _ -> False
        responseStaleDecisions (committedResponse c) `shouldBe` []
    it "FR-COR-010 reports the confirmed decisions based on the earlier revision" $ do
        s <- bookCreated
        p <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            earlier = committedState p
        c <-
            expectCommitted
                ( reviseFact
                    (envOn 3)
                    earlier
                    (ReviseFactRequest Nothing (responseFact (committedResponse p)) CorrectsRecord revised "請求額の訂正")
                )
        decision <-
            expectResolved (resolveDecision (bookDecisions earlier) (responseDecision (committedResponse p)))
        responseStaleDecisions (committedResponse c)
            `shouldBe` [displayDecisionIn (bookDecisions (committedState c)) decision]
    it "rejects revising a draft through the domain" $ do
        (s, i) <- recordedFact 2 AsDraft =<< bookCreated
        reviseFact
            (envOn 3)
            s
            (ReviseFactRequest Nothing (displayFactIn (bookFacts s) i) CorrectsRecord revised "訂正")
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, i) <- recordedFact 2 AsConfirmed =<< bookCreated
        requestErrors
            ( reviseFact
                (envOn 3)
                s
                (ReviseFactRequest Nothing (displayFactIn (bookFacts s) i) CorrectsRecord revised "")
            )
            `shouldBe` [EmptyReason "reason"]
