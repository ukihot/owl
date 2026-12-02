-- | 仕訳の転記（FR-JNL-001, AC-031）。
module Owl.Application.Command.Journal.PostJournalSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Journal.PostJournal
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Journal.PostJournal
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveEntry)
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book
import Owl.Domain.Ledger.Journal (EntryStatus (..), entryStatus, findEntry)
import Support.AppFixtures


spec :: Spec
spec = describe "postJournal" $ do
    it "posts a draft addressed by its short id" $ do
        s <- bookCreated
        recorded <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        let
            st = committedState recorded
            entry = responseEntry (committedResponse recorded)
        posted <- expectCommitted (postJournal (envOn 3) st (PostJournalRequest entry []))
        entryRef <- expectResolved (resolveEntry (bookLedger (committedState posted)) entry)
        entryStatus <$> findEntry entryRef (bookLedger (committedState posted)) `shouldBe` Just Posted
    it "rejects posting twice through the domain (J6)" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase)
        postJournal
            (envOn 3)
            (committedState c)
            (PostJournalRequest (responseEntry (committedResponse c)) [])
            `shouldSatisfy` isRejected
    it "rejects an unknown entry before reaching the domain" $ do
        s <- bookCreated
        requestErrors (postJournal (envOn 3) s (PostJournalRequest "JE-00000000" []))
            `shouldBe` [UnknownReference "JE-00000000"]
