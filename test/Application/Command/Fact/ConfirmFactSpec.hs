-- | 下書きの経済的事実の確定（FR-EVT-002）。
module Application.Command.Fact.ConfirmFactSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Fact.ConfirmFact
import Application.Port.Fact.ConfirmFact
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Fact (InitialFactStatus (..))
import Support.AppFixtures

import Domain.Fact qualified as Fact


spec :: Spec
spec = describe "confirmFact" $ do
    it "FR-EVT-002 confirms a draft" $ do
        (s, i) <- recordedFact 2 AsDraft =<< bookCreated
        c <- expectCommitted (confirmFact (envOn 3) s (ConfirmFactRequest (displayFactIn (bookFacts s) i)))
        (Fact.factStatus <$> Fact.findFact i (bookFacts (committedState c))) `shouldBe` Just Fact.Confirmed
    it "rejects confirming a confirmed fact through the domain" $ do
        (s, i) <- recordedFact 2 AsConfirmed =<< bookCreated
        confirmFact (envOn 3) s (ConfirmFactRequest (displayFactIn (bookFacts s) i))
            `shouldSatisfy` isRejected
