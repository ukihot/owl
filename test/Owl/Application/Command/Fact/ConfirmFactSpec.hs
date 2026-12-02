-- | 下書きの経済的事実の確定（FR-EVT-002）。
module Owl.Application.Command.Fact.ConfirmFactSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.ConfirmFact
import Owl.Application.Port.Fact.ConfirmFact
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Fact (InitialFactStatus (..))
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact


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
