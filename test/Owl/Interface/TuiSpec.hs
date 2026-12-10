-- | 入力欄の送信：コントローラー → ユースケース → 保存 → プレゼンター（UC-001, 要件 7.1）。
module Owl.Interface.TuiSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Owl.Domain.Book (bookChart, bookCounterparties, bookLedger)
import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Infrastructure.OpenBook
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Book.CreateBook (BookField (..), bookFields)
import Owl.Interface.Controller.Chart.AddSubaccount (AddSubaccountField (..), addSubaccountFields)
import Owl.Interface.Controller.Journal.ReverseJournal (ReversalField (..), reversalFields)
import Owl.Interface.Controller.Master.RegisterCounterparty
    ( RegisterCounterpartyField (..)
    , registerCounterpartyFields
    )
import Owl.Interface.Controller.Transaction.RecordTransaction
    ( TransactionField (..)
    , transactionFields
    )
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Tui
import Owl.Query.MasterView (counterpartyRowName, counterpartyView)
import Support.AppFixtures (filled, mentions, purchaseTyped)
import Support.Store (storedTxCount, testPeer)
import Support.TempDir (withTempDir)

import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Ledger.Journal qualified as Journal


today :: Day
today = fromGregorian 2027 3 1


opened :: FilePath -> IO OpenBook
opened root = openBook testPeer (User "owner") root >>= either (fail . show) pure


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
        storedTxCount root `shouldReturn` 2
    it "keeps the book unchanged and names the field when a field cannot be read" $ withTempDir \root -> do
        s0 <- opened root
        (next, shown) <-
            submit English s0 BookForm (filled (bookFields today) [(YearStartField, "someday")])
        (fmap openedTips next, noticeTone shown) `shouldBe` (Nothing, Failed)
        shown `shouldSatisfy` mentions "Year start"
        storedTxCount root `shouldReturn` 0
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
        storedTxCount root `shouldReturn` 1
    it
        "FR-MST-008 AC-099 registers a counterparty and a sub-account from the master forms, then records a transaction with them"
        $ withTempDir \root -> do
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
            s2 <-
                saved
                    =<< submit
                        Japanese
                        s1
                        RegisterCounterpartyForm
                        ( filled
                            registerCounterpartyFields
                            [(RegisterCounterpartyName, "機材商事"), (RegisterCounterpartyRoles, "supplier")]
                        )
            map counterpartyRowName (counterpartyView (bookCounterparties (openedState s2))) `shouldBe` ["機材商事"]
            (next, shown) <-
                submit
                    Japanese
                    s2
                    AddSubaccountForm
                    (filled (addSubaccountFields "1012") [(AddSubaccountCode, "01"), (AddSubaccountName, "みどり銀行")])
            s3 <- saved (next, shown)
            shown `shouldSatisfy` mentions "01"
            fmap
                (length . Account.subaccountsOf)
                (Account.findAccountByCode "1012" (bookChart (openedState s3)))
                `shouldBe` Just 1
            s4 <-
                saved
                    =<< submit
                        English
                        s3
                        TransactionForm
                        (filled (transactionFields today) (purchaseTyped <> [(CounterpartyField, "機材商事")]))
            length (Journal.findPostedEntries (bookLedger (openedState s4))) `shouldBe` 1
            storedTxCount root `shouldReturn` 4
