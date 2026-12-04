-- | 経済的事実の手入力による記録（FR-EVT-001, FR-EVT-003）。
module Owl.Application.Command.Fact.RecordFactSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.RecordFact
import Owl.Application.Port.Fact.RecordFact
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Fact (InitialFactStatus (..))
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact


recorded :: InitialFactStatus -> IO (BookState, Maybe Fact.BusinessEvent)
recorded status = do
    s <- bookCreated
    c <-
        expectCommitted
            (recordFact (envOn 2) s (RecordFactRequest Nothing purchaseContent status "請求書に基づき手入力"))
    let
        later = committedState c
    i <- expectResolved (resolveFact (bookFacts later) (responseRecordedFact (committedResponse c)))
    pure (later, Fact.findFact i (bookFacts later))


spec :: Spec
spec = describe "recordFact" $ do
    it "FR-EVT-001 FR-EVT-003 records a confirmed manual fact with the reason for manual entry" $ do
        (_, fact) <- recorded AsConfirmed
        (Fact.factStatus <$> fact) `shouldBe` Just Fact.Confirmed
        (Fact.amount . Fact.revisionContent . Fact.currentRevision <$> fact)
            `shouldBe` Just (Money JPY 100000)
        (Fact.factOrigin <$> fact) `shouldSatisfy` \case Just (Fact.Manual _) -> True; _ -> False
    it "FR-EVT-002 records a draft fact" $ do
        (_, fact) <- recorded AsDraft
        (Fact.factStatus <$> fact) `shouldBe` Just Fact.Draft
    it "reports a non-positive amount and an empty reason at once" $ do
        s <- bookCreated
        requestErrors
            (recordFact (envOn 2) s (RecordFactRequest Nothing purchaseContent {fcAmount = 0} AsConfirmed " "))
            `shouldBe` [NonPositiveAmount 0, EmptyReason "reason"]
