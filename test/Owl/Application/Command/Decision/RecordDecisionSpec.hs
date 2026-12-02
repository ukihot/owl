-- | 会計判断の記録（FR-DEC-001, FR-DEC-004）。
module Owl.Application.Command.Decision.RecordDecisionSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Owl.Application.Command.Decision.RecordDecision
import Owl.Application.Command.Env
import Owl.Application.Port.Decision.RecordDecision
import Owl.Application.Port.Resolve.Input
    ( DecisionRequest (..)
    , JournalRequest (..)
    , OutcomeRequest (..)
    )
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Decision (DecisionKind (..))
import Owl.Domain.Fact (InitialFactStatus (..))
import Owl.Domain.Policy (Treatment (..))
import Support.AppFixtures

import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Ledger.Journal qualified as Journal


notRecognized :: Text -> DecisionRequest
notRecognized fact =
    (capitalize fact)
        { drKind = NonRecognition
        , drTreatment = NoEntry
        , drOutcome = NoPostingBecause (Just "見積りのみで取引は未成立")
        , drReason = Just "契約前のため認識しない"
        }


spec :: Spec
spec = describe "recordDecision" $ do
    it "FR-DEC-004 proposes and confirms at once, leaving the entry as a draft when not posting" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                ( recordDecision
                    (envOn 3)
                    s
                    ( RecordDecisionRequest
                        (capitalize (displayFactIn (bookFacts s) fact))
                        (Just (JournalRequest "機材の購入" False))
                    )
                )
        let
            later = committedState c
        d <-
            expectResolved
                (resolveDecision (bookDecisions later) (responseRecordedDecision (committedResponse c)))
        entryRef <-
            maybe (fail "expected a journal entry") pure (responseRecordedEntry (committedResponse c))
        e <- expectResolved (resolveEntry (bookLedger later) entryRef)
        (Decision.decisionStatus <$> Decision.findDecision d (bookDecisions later))
            `shouldBe` Just Decision.Confirmed
        (Journal.entryStatus <$> Journal.findEntry e (bookLedger later)) `shouldBe` Just Journal.Draft
    it "FR-DEC-002 records a non-recognition decision without a journal entry" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                ( recordDecision
                    (envOn 3)
                    s
                    (RecordDecisionRequest (notRecognized (displayFactIn (bookFacts s) fact)) Nothing)
                )
        responseRecordedEntry (committedResponse c) `shouldBe` Nothing
    it "rejects a non-recognition decision without a reason through the domain" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        let
            request = (notRecognized (displayFactIn (bookFacts s) fact)) {drReason = Nothing}
        recordDecision (envOn 3) s (RecordDecisionRequest request Nothing) `shouldSatisfy` isRejected
    it "rejects a journal for a decision without postings through the domain" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        recordDecision
            (envOn 3)
            s
            ( RecordDecisionRequest
                (notRecognized (displayFactIn (bookFacts s) fact))
                (Just (JournalRequest "x" False))
            )
            `shouldSatisfy` isRejected
