-- | 仕訳の取消（FR-COR-001, J10）。
module Application.Command.Journal.ReverseJournalSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Journal.ReverseJournal
import Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Application.Port.Journal.ReverseJournal
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveClearing, resolveEntry)
import Domain.Book
import Domain.Clearing (ClearingStatus (..), clearingStatus, findClearing)
import Domain.Ledger.Journal
    ( EntryStatus (..)
    , JournalError (..)
    , entryStatus
    , findEntry
    , reversedBy
    )
import Support.AppFixtures


spec :: Spec
spec = describe "reverseJournal" $ do
    it "reverses an entry without clearings and links the reversal" $ do
        sc <- scenario
        c <-
            expectCommitted
                ( reverseJournal
                    (envOn 4)
                    (scState sc)
                    (ReverseJournalRequest (scPayment sc) (read "2027-03-01") "誤った金額" False)
                )
        let
            st = committedState c
        original <- expectResolved (resolveEntry (bookLedger st) (scPayment sc))
        reversal <- expectResolved (resolveEntry (bookLedger st) (responseReversal (committedResponse c)))
        reversedBy <$> findEntry original (bookLedger st) `shouldBe` Just (Just reversal)
        entryStatus <$> findEntry reversal (bookLedger st) `shouldBe` Just Posted
        responseCancelledClearings (committedResponse c) `shouldBe` []
    it "J10 refuses to reverse an entry with an active clearing unless asked to cancel clearings" $ do
        (sc, c) <- cleared
        reverseJournal
            (envOn 5)
            (committedState c)
            (ReverseJournalRequest (scPayment sc) (read "2027-03-01") "誤った金額" False)
            `shouldSatisfy` \case
                Left (Rejected es) -> any (\case BookJournalError (HasActiveClearings _ _) -> True; _ -> False) es
                _ -> False
    it "J10 cancels the clearings and reverses the entry in one transaction when explicitly asked" $ do
        (sc, c) <- cleared
        done <-
            expectCommitted
                ( reverseJournal
                    (envOn 5)
                    (committedState c)
                    (ReverseJournalRequest (scPayment sc) (read "2027-03-01") "誤った金額" True)
                )
        responseCancelledClearings (committedResponse done)
            `shouldBe` [responseClearing (committedResponse c)]
        i <-
            expectResolved
                (resolveClearing (bookClearing (committedState done)) (responseClearing (committedResponse c)))
        clearingStatus <$> findClearing i (bookClearing (committedState done))
            `shouldSatisfy` \case Just (Cancelled _) -> True; _ -> False
    it "rejects an empty reason, naming the field" $ do
        sc <- scenario
        requestErrors
            ( reverseJournal
                (envOn 4)
                (scState sc)
                (ReverseJournalRequest (scPayment sc) (read "2027-03-01") " " False)
            )
            `shouldBe` [EmptyReason "reason"]
