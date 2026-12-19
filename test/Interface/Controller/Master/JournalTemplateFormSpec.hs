-- | 仕訳辞書の入力欄の読み書き（FR-MST-005）。
module Interface.Controller.Master.JournalTemplateFormSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Application.Port.Resolve.Input (TemplateLineRequest (..))
import Domain.Book.Account (Side (..))
import Interface.Controller.Master.JournalTemplateForm


spec :: Spec
spec = do
    describe "parseTemplateLines" $ do
        it "reads account, sub-account, side, amount and counterparty" $
            parseTemplateLines "5110::dr::CP-12345678; 1012:01:cr:3000"
                `shouldBe` Just
                    ( TemplateLineRequest "5110" Nothing (Just "CP-12345678") Debit Nothing
                        :| [TemplateLineRequest "1012" (Just "01") Nothing Credit (Just 3000)]
                    )
        it "reads the short form without a sub-account" $
            parseTemplateLines "5110:dr:3,000;1012:cr"
                `shouldBe` Just
                    ( TemplateLineRequest "5110" Nothing Nothing Debit (Just 3000)
                        :| [TemplateLineRequest "1012" Nothing Nothing Credit Nothing]
                    )
        it "rejects unreadable lines" $ do
            parseTemplateLines "" `shouldBe` Nothing
            parseTemplateLines "5110" `shouldBe` Nothing
            parseTemplateLines "5110:xx:100" `shouldBe` Nothing
            parseTemplateLines "5110:dr:abc" `shouldBe` Nothing
            parseTemplateLines ":dr:100" `shouldBe` Nothing
            parseTemplateLines "5110:dr:100:extra:more:fields" `shouldBe` Nothing
    describe "formatTemplateLines" $
        it "round-trips through parseTemplateLines" $ do
            let
                formatted =
                    formatTemplateLines
                        [ ("5110", Nothing, Debit, Nothing, Just "CP-12345678")
                        , ("1012", Just "01", Credit, Just 3000, Nothing)
                        ]
            parseTemplateLines formatted
                `shouldBe` Just
                    ( TemplateLineRequest "5110" Nothing (Just "CP-12345678") Debit Nothing
                        :| [TemplateLineRequest "1012" (Just "01") Nothing Credit (Just 3000)]
                    )
    describe "search terms and amounts" $ do
        it "splits and rejoins search terms" $ do
            parseSearchTerms "消耗品, shomohin ," `shouldBe` ["消耗品", "shomohin"]
            parseSearchTerms "" `shouldBe` []
            formatSearchTerms ["消耗品", "shomohin"] `shouldBe` "消耗品, shomohin"
        it "reads amount assignments" $ do
            parseTemplateAmounts "" `shouldBe` Just []
            parseTemplateAmounts "1=3000, 2=3000" `shouldBe` Just [(1, 3000), (2, 3000)]
            parseTemplateAmounts "1" `shouldBe` Nothing
            parseTemplateAmounts "x=100" `shouldBe` Nothing
            parseTemplateAmounts "1=abc" `shouldBe` Nothing
