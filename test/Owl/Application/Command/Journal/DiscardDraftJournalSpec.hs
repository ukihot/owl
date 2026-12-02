-- | 仕訳下書きの破棄（FR-JNL-002, J6）。
module Owl.Application.Command.Journal.DiscardDraftJournalSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Journal.DiscardDraftJournal
import Owl.Application.Port.Journal.DiscardDraftJournal
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "discardDraftJournal" $ do
    it "FR-JNL-002 discards a draft" $ do
        (s, e) <- drafted
        let
            ref = displayEntryIn (bookLedger s) e
        c <- expectCommitted (discardDraftJournal (envOn 3) s (DiscardDraftJournalRequest ref))
        Journal.findEntry e (bookLedger (committedState c)) `shouldBe` Nothing
        responseDiscardedEntry (committedResponse c) `shouldBe` ref
    it "J6 rejects discarding a posted entry through the domain" $ do
        sc <- scenario
        discardDraftJournal (envOn 4) (scState sc) (DiscardDraftJournalRequest (scPurchase sc))
            `shouldSatisfy` isRejected
