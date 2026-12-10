-- | 提案中の会計判断の確定（FR-DEC-004）。
module Application.Command.Decision.ConfirmDecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Application.Command.Decision.ConfirmDecision
import Application.Command.Env
import Application.Port.Decision.ConfirmDecision
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (JournalRequest (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "confirmDecision" $ do
    it "FR-DEC-004 confirms a proposal and posts the journal entry that originates from it" $ do
        (s, _, d) <- proposed
        c <-
            expectCommitted
                ( confirmDecision
                    (envOn 4)
                    s
                    (ConfirmDecisionRequest (displayDecisionIn (bookDecisions s) d) (Just (JournalRequest "機材の購入" True)))
                )
        let
            later = committedState c
            ledger = bookLedger later
        (Decision.decisionStatus <$> Decision.findDecision d (bookDecisions later))
            `shouldBe` Just Decision.Confirmed
        entryRef <-
            maybe (fail "expected a journal entry") pure (responseConfirmedEntry (committedResponse c))
        e <- expectResolved (resolveEntry ledger entryRef)
        (Journal.origin <$> Journal.findEntry e ledger) `shouldBe` Just (Journal.FromDecisions (d :| []))
        (Journal.entryStatus <$> Journal.findEntry e ledger) `shouldBe` Just Journal.Posted
    it "rejects confirming postings without a journal through the domain" $ do
        (s, _, d) <- proposed
        confirmDecision (envOn 4) s (ConfirmDecisionRequest (displayDecisionIn (bookDecisions s) d) Nothing)
            `shouldSatisfy` isRejected
    it "rejects confirming twice through the domain" $ do
        (s, _, d) <- proposed
        c <-
            expectCommitted
                ( confirmDecision
                    (envOn 4)
                    s
                    (ConfirmDecisionRequest (displayDecisionIn (bookDecisions s) d) (Just (JournalRequest "機材" False)))
                )
        let
            later = committedState c
        confirmDecision
            (envOn 5)
            later
            ( ConfirmDecisionRequest
                (displayDecisionIn (bookDecisions later) d)
                (Just (JournalRequest "機材" False))
            )
            `shouldSatisfy` isRejected
    it "rejects an unknown decision before reaching the domain" $ do
        s <- bookCreated
        requestErrors (confirmDecision (envOn 2) s (ConfirmDecisionRequest "DEC-00000000" Nothing))
            `shouldBe` [UnknownReference "DEC-00000000"]
