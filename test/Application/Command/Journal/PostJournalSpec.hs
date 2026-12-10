-- | 仕訳の転記（FR-JNL-001, AC-031）。
module Application.Command.Journal.PostJournalSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Journal.PostJournal
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Journal.PostJournal
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Ledger.Journal (EntryStatus (..), entryStatus, findEntry)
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
