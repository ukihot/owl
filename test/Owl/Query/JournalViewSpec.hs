-- | 読み取りモデル：仕訳の一覧（FR-TRC-001, FR-COR-001）。
module Owl.Query.JournalViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Command.Journal.ReverseJournal (reverseJournal)
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Journal.ReverseJournal
import Owl.Application.Port.Resolve.Reference (resolveEntry)
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book (bookLedger)
import Owl.Domain.Ledger.Journal (EntryStatus (..), Origin (..))
import Owl.Query.JournalView
import Support.AppFixtures


spec :: Spec
spec = describe "journalView" $ do
    it "lists nothing for a book without entries" $ do
        s <- bookCreated
        journalView (bookLedger s) `shouldBe` []
    it "FR-TRC-001 shows an entry with its date, description, status, total and origin" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            ledger = bookLedger (committedState c)
        e <- expectResolved (resolveEntry ledger (responseEntry (committedResponse c)))
        case journalView ledger of
            [row] -> do
                (rowEntry row, rowDate row, rowDescription row) `shouldBe` (e, fromGregorian 2027 2 10, "機材の購入")
                (rowStatus row, rowAmount row, rowReversedBy row) `shouldBe` (Posted, 100000, Nothing)
                rowOrigin row `shouldSatisfy` \case
                    FromDecisions _ -> True
                    _ -> False
            rows -> expectationFailure ("expected one row, got " <> show rows)
    it "shows an unposted entry as a draft" $ do
        c <-
            expectCommitted . (\s -> recordTransaction (envOn 2) s purchase {rtPost = False}) =<< bookCreated
        map rowStatus (journalView (bookLedger (committedState c))) `shouldBe` [Draft]
    it "FR-COR-001 keeps the reversed entry, links it to its reversal and orders by accounting date" $ do
        p <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        original <-
            expectResolved (resolveEntry (bookLedger (committedState p)) (responseEntry (committedResponse p)))
        r <-
            expectCommitted
                ( reverseJournal
                    (envOn 3)
                    (committedState p)
                    ( ReverseJournalRequest
                        (responseEntry (committedResponse p))
                        (fromGregorian 2027 2 11)
                        "金額の誤り"
                        False
                    )
                )
        let
            ledger = bookLedger (committedState r)
        reversal <- expectResolved (resolveEntry ledger (responseReversal (committedResponse r)))
        case journalView ledger of
            [first, second] -> do
                (rowEntry first, rowReversedBy first) `shouldBe` (original, Just reversal)
                (rowEntry second, rowDate second, rowReversedBy second)
                    `shouldBe` (reversal, fromGregorian 2027 2 11, Nothing)
                rowOrigin second `shouldSatisfy` \case
                    ReversalOf target _ -> target == original
                    _ -> False
            rows -> expectationFailure ("expected two rows, got " <> show rows)
