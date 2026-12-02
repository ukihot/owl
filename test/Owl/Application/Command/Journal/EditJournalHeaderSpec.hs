-- | 仕訳下書きの日付・摘要の変更（FR-JNL-002, J6）。
module Owl.Application.Command.Journal.EditJournalHeaderSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Journal.EditJournalHeader
import Owl.Application.Port.Journal.EditJournalHeader
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "editJournalHeader" $ do
    it "FR-JNL-002 changes the accounting date and the description of a draft" $ do
        (s, e) <- drafted
        c <-
            expectCommitted
                ( editJournalHeader
                    (envOn 3)
                    s
                    (EditJournalHeaderRequest (displayEntryIn (bookLedger s) e) (read "2027-02-16") "文具の購入")
                )
        let
            entry = Journal.findEntry e (bookLedger (committedState c))
        (Journal.accountingDate <$> entry) `shouldBe` Just (read "2027-02-16")
        (Journal.description <$> entry) `shouldBe` Just "文具の購入"
    it "J6 rejects changing a posted entry through the domain" $ do
        sc <- scenario
        editJournalHeader
            (envOn 4)
            (scState sc)
            (EditJournalHeaderRequest (scPurchase sc) (read "2027-02-11") "x")
            `shouldSatisfy` isRejected
    it "rejects an ambiguous-looking but too short reference before reaching the domain" $ do
        s <- bookCreated
        requestErrors
            (editJournalHeader (envOn 2) s (EditJournalHeaderRequest "JE-1" (read "2027-02-11") "x"))
            `shouldBe` [TooShortReference "JE-1"]
