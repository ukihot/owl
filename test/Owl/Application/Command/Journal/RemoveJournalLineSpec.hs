-- | 仕訳下書きの明細の削除（FR-JNL-002, J6）。
module Owl.Application.Command.Journal.RemoveJournalLineSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Journal.RemoveJournalLine
import Owl.Application.Port.Journal.RemoveJournalLine
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "removeJournalLine" $ do
    it "FR-JNL-002 removes a line from a draft" $ do
        (s, e) <- drafted
        c <-
            expectCommitted
                (removeJournalLine (envOn 3) s (RemoveJournalLineRequest (displayEntryIn (bookLedger s) e <> "/2")))
        (map Journal.lineNo . Journal.journalLines <$> Journal.findEntry e (bookLedger (committedState c)))
            `shouldBe` Just [1]
    it "rejects a line that does not exist through the domain" $ do
        (s, e) <- drafted
        removeJournalLine (envOn 3) s (RemoveJournalLineRequest (displayEntryIn (bookLedger s) e <> "/9"))
            `shouldSatisfy` isRejected
    it "J6 rejects removing a line of a posted entry through the domain" $ do
        sc <- scenario
        removeJournalLine (envOn 4) (scState sc) (RemoveJournalLineRequest (scPurchase sc <> "/1"))
            `shouldSatisfy` isRejected
