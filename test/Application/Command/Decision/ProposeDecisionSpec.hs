-- | 会計判断の提案（FR-DEC-001）。
module Application.Command.Decision.ProposeDecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Application.Command.Decision.ProposeDecision
import Application.Command.Env
import Application.Port.Decision.ProposeDecision
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input
    ( DecisionRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Decision (DecisionKind (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Ledger.Journal (findDraftEntries)
import Support.AppFixtures

import Domain.Decision qualified as Decision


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
