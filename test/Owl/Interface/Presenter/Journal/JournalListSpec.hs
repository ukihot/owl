-- | プレゼンター：仕訳の一覧の行（FR-TRC-001, FR-COR-001）。
module Owl.Interface.Presenter.Journal.JournalListSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Command.Journal.ReverseJournal (reverseJournal)
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Journal.ReverseJournal
import Owl.Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book (bookLedger)
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.Journal.JournalList
import Support.AppFixtures


spec :: Spec
spec = describe "journalRows" $ do
    it "FR-TRC-001 shows the date, short id, status, grouped amount and description" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        journalRows English (bookLedger (committedState c))
            `shouldBe` [ RowView
                            (responseEntry (committedResponse c))
                            ["2027-02-10", responseEntry (committedResponse c), "posted", "100,000", "機材の購入", ""]
                       ]
    it "FR-COR-001 shows which entry reversed which" $ do
        p <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        r <-
            expectCommitted
                ( reverseJournal
                    (envOn 3)
                    (committedState p)
                    (ReverseJournalRequest (responseEntry (committedResponse p)) (fromGregorian 2027 2 11) "誤り" False)
                )
        originalId <-
            expectResolved (resolveEntry (bookLedger (committedState p)) (responseEntry (committedResponse p)))
        let
            ledger = bookLedger (committedState r)
            rows = journalRows English ledger
            reversal = responseReversal (committedResponse r)
            -- 後の記録と短縮 ID が衝突し得るので、最終状態での表示形式と比べる
            original = displayEntryIn ledger originalId
        map rowRef rows `shouldBe` [original, reversal]
        map (lastCell . rowCells) rows
            `shouldBe` ["reversed by " <> reversal, "reverses " <> original]
    it "UX-019 shows the status and relations in Japanese when chosen" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        map rowCells (journalRows Japanese (bookLedger (committedState c)))
            `shouldBe` [["2027-02-10", responseEntry (committedResponse c), "確定", "100,000", "機材の購入", ""]]
    it "titles the screen with the book's name and speaks the chosen language" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            screen = presentJournal Japanese (Just "shop") (bookLedger (committedState c))
        (screenTitle screen, length (screenRows screen)) `shouldBe` ("owl · shop", 1)
        screenHelp screen `shouldSatisfy` T.isInfixOf "設定"
        screenTitle (presentJournal English Nothing (bookLedger (committedState c))) `shouldBe` "owl"
    it "groups digits by thousands" $
        map groupDigits [0, 999, 1000, 100000, 1234567, 18446744073709551616]
            `shouldBe` ["0", "999", "1,000", "100,000", "1,234,567", "18,446,744,073,709,551,616"]
    where
        lastCell = \case
            [] -> ""
            cells -> last cells
