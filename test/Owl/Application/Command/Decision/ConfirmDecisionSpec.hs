-- | 提案中の会計判断の確定（FR-DEC-004）。
module Owl.Application.Command.Decision.ConfirmDecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Command.Decision.ConfirmDecision
import Owl.Application.Command.Env
import Owl.Application.Port.Decision.ConfirmDecision
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (JournalRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Ledger.Journal qualified as Journal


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
