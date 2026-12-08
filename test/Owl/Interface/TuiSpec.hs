-- | 入力欄の送信：コントローラー → ユースケース → 保存 → プレゼンター（UC-001, 要件 7.1）。
module Owl.Interface.TuiSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Owl.Domain.Book (bookLedger)
import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Infrastructure.OpenBook
import Owl.Infrastructure.Store.Tx (txFiles)
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Book.CreateBook (BookField (..), bookFields)
import Owl.Interface.Controller.Journal.ReverseJournal (ReversalField (..), reversalFields)
import Owl.Interface.Controller.Transaction.RecordTransaction (transactionFields)
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Tui
import Support.AppFixtures (filled, mentions, purchaseTyped)
import Support.TempDir (withTempDir)

import Owl.Domain.Ledger.Journal qualified as Journal


today :: Day
today = fromGregorian 2027 3 1


opened :: FilePath -> IO OpenBook
opened root = openBook (User "owner") root >>= either (fail . show) pure


saved :: (Maybe OpenBook, Notice) -> IO OpenBook
saved = \case
    (Just s, Notice Succeeded _) -> pure s
    (_, n) -> fail ("expected a saved form, got " <> show n)


spec :: Spec
spec = describe "submit" $ do
    it "UC-001 7.1 creates a book and records a transaction from the forms, saving each" $ withTempDir \root -> do
        s0 <- opened root
        s1 <-
            saved
                =<< submit
                    English
                    s0
                    BookForm
                    ( filled
                        (bookFields today)
                        [ (BookNameField, "shop")
                        , (EntityNameField, "x")
                        , (OfficeNameField, "store")
                        , (OfficeAddressField, "Tokyo")
                        ]
                    )
        (next, shown) <- submit English s1 TransactionForm (filled (transactionFields today) purchaseTyped)
        s2 <- saved (next, shown)
        shown `shouldSatisfy` mentions "posted"
        length (Journal.findPostedEntries (bookLedger (openedState s2))) `shouldBe` 1
        length <$> txFiles root `shouldReturn` 2
    it "keeps the book unchanged and names the field when a field cannot be read" $ withTempDir \root -> do
        s0 <- opened root
        (next, shown) <-
            submit English s0 BookForm (filled (bookFields today) [(YearStartField, "someday")])
        (fmap openedTips next, noticeTone shown) `shouldBe` (Nothing, Failed)
        shown `shouldSatisfy` mentions "Year start"
        txFiles root `shouldReturn` []
    it "keeps the book unchanged when the use case refuses" $ withTempDir \root -> do
        s0 <- opened root
        s1 <-
            saved
                =<< submit
                    English
                    s0
                    BookForm
                    ( filled
                        (bookFields today)
                        [ (BookNameField, "shop")
                        , (EntityNameField, "x")
                        , (OfficeNameField, "store")
                        , (OfficeAddressField, "Tokyo")
                        ]
                    )
        (next, shown) <-
            submit
                English
                s1
                ReversalForm
                (filled (reversalFields "JE-00000000" today) [(ReversalReasonField, "誤り")])
        (fmap openedTips next, noticeTone shown) `shouldBe` (Nothing, Failed)
        length <$> txFiles root `shouldReturn` 1
