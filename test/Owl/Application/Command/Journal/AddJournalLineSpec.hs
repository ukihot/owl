-- | 仕訳下書きへの明細の追加（FR-JNL-002, J6）。
module Owl.Application.Command.Journal.AddJournalLineSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Journal.AddJournalLine
import Owl.Application.Port.Journal.AddJournalLine
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (LineRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Shared.Id (LineId (..))
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


memoLine :: LineRequest
memoLine = LineRequest "5199" Debit 500 Nothing Nothing (Just "送料") Nothing Nothing


spec :: Spec
spec = describe "addJournalLine" $ do
    it "FR-JNL-002 adds a line to a draft and responds with a resolvable line reference" $ do
        (s, e) <- drafted
        c <-
            expectCommitted
                (addJournalLine (envOn 3) s (AddJournalLineRequest (displayEntryIn (bookLedger s) e) memoLine))
        let
            ledger = bookLedger (committedState c)
        resolveLine ledger (responseAddedLine (committedResponse c)) `shouldBe` Right (LineId e 3)
        (length . Journal.journalLines <$> Journal.findEntry e ledger) `shouldBe` Just 3
    it "J6 rejects adding a line to a posted entry through the domain" $ do
        sc <- scenario
        addJournalLine (envOn 4) (scState sc) (AddJournalLineRequest (scPurchase sc) memoLine)
            `shouldSatisfy` isRejected
    it "reports an unknown entry and an unknown account at once" $ do
        s <- bookCreated
        requestErrors
            (addJournalLine (envOn 2) s (AddJournalLineRequest "JE-00000000" memoLine {lrAccount = "9999"}))
            `shouldBe` [UnknownReference "JE-00000000", UnknownAccountCode "9999"]
