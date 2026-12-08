-- | 会計判断の提案（FR-DEC-001）。
module Owl.Application.Command.Decision.ProposeDecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Command.Decision.ProposeDecision
import Owl.Application.Command.Env
import Owl.Application.Port.Decision.ProposeDecision
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input
    ( DecisionRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Decision (DecisionKind (..))
import Owl.Domain.Fact (InitialFactStatus (..))
import Owl.Domain.Ledger.Journal (findDraftEntries)
import Support.AppFixtures

import Owl.Domain.Decision qualified as Decision


spec :: Spec
spec = describe "proposeDecision" $ do
    it "FR-DEC-001 records a proposal without creating a journal entry" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                (proposeDecision (envOn 3) s (ProposeDecisionRequest (capitalize (displayFactIn (bookFacts s) fact))))
        let
            later = committedState c
        d <-
            expectResolved
                (resolveDecision (bookDecisions later) (responseProposedDecision (committedResponse c)))
        (Decision.decisionStatus <$> Decision.findDecision d (bookDecisions later))
            `shouldBe` Just Decision.Proposed
        (Decision.inputActor . Decision.decisionInput <$> Decision.findDecision d (bookDecisions later))
            `shouldBe` Just (envActor (envOn 3))
        findDraftEntries (bookLedger later) `shouldBe` []
    it "reports an unknown subject, an unknown account and an empty reason at once" $ do
        s <- bookCreated
        let
            request =
                (capitalize "EVT-00000000")
                    { drOutcome = PostLines (LineRequest "9999" Debit 1 Nothing Nothing Nothing Nothing Nothing :| [])
                    , drReason = Just ""
                    }
        requestErrors (proposeDecision (envOn 2) s (ProposeDecisionRequest request))
            `shouldBe` [UnknownReference "EVT-00000000", UnknownAccountCode "9999", EmptyReason "reason"]
    it "rejects postings for a non-recognition decision through the domain" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        let
            request = (capitalize (displayFactIn (bookFacts s) fact)) {drKind = NonRecognition}
        proposeDecision (envOn 3) s (ProposeDecisionRequest request) `shouldSatisfy` isRejected
    it "rejects a draft fact as the subject through the domain" $ do
        (s, fact) <- recordedFact 2 AsDraft =<< bookCreated
        proposeDecision (envOn 3) s (ProposeDecisionRequest (capitalize (displayFactIn (bookFacts s) fact)))
            `shouldSatisfy` isRejected
