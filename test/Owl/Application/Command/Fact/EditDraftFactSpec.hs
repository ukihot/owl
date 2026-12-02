-- | 下書きの経済的事実の編集（FR-EVT-002）。
module Owl.Application.Command.Fact.EditDraftFactSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.EditDraftFact
import Owl.Application.Port.Fact.EditDraftFact
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Fact (InitialFactStatus (..))
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact


spec :: Spec
spec = describe "editDraftFact" $ do
    it "FR-EVT-002 replaces the content of a draft" $ do
        (s, i) <- recordedFact 2 AsDraft =<< bookCreated
        let
            content = purchaseContent {fcDescription = "機材の購入（型番を訂正）"}
        c <-
            expectCommitted
                (editDraftFact (envOn 3) s (EditDraftFactRequest (displayFactIn (bookFacts s) i) content))
        ( Fact.description . Fact.revisionContent . Fact.currentRevision
                <$> Fact.findFact i (bookFacts (committedState c))
            )
            `shouldBe` Just "機材の購入（型番を訂正）"
    it "rejects editing a confirmed fact through the domain (confirmed facts are revised, not edited)" $ do
        (s, i) <- recordedFact 2 AsConfirmed =<< bookCreated
        editDraftFact (envOn 3) s (EditDraftFactRequest (displayFactIn (bookFacts s) i) purchaseContent)
            `shouldSatisfy` isRejected
    it "rejects an unknown fact and a non-positive amount at once" $ do
        s <- bookCreated
        requestErrors
            (editDraftFact (envOn 2) s (EditDraftFactRequest "EVT-00000000" purchaseContent {fcAmount = -1}))
            `shouldBe` [UnknownReference "EVT-00000000", NonPositiveAmount (-1)]
