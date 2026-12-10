-- | 下書きの経済的事実の破棄（FR-EVT-002）。
module Application.Command.Fact.DiscardDraftFactSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Fact.DiscardDraftFact
import Application.Port.Fact.DiscardDraftFact
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Fact (InitialFactStatus (..))
import Support.AppFixtures

import Domain.Fact qualified as Fact


spec :: Spec
spec = describe "discardDraftFact" $ do
    it "FR-EVT-002 discards a draft" $ do
        (s, i) <- recordedFact 2 AsDraft =<< bookCreated
        c <-
            expectCommitted
                (discardDraftFact (envOn 3) s (DiscardDraftFactRequest (displayFactIn (bookFacts s) i)))
        Fact.findFact i (bookFacts (committedState c)) `shouldBe` Nothing
    it "rejects discarding a confirmed fact through the domain" $ do
        (s, i) <- recordedFact 2 AsConfirmed =<< bookCreated
        discardDraftFact (envOn 3) s (DiscardDraftFactRequest (displayFactIn (bookFacts s) i))
            `shouldSatisfy` isRejected
    it "rejects a reference of another kind before reaching the domain" $ do
        s <- bookCreated
        requestErrors (discardDraftFact (envOn 2) s (DiscardDraftFactRequest "DEC-00000000"))
            `shouldBe` [WrongReferenceKind "DEC-00000000"]
