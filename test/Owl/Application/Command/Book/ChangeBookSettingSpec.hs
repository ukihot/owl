-- | 帳簿設定の変更（FR-BOOK-003, B2, B3）。
module Owl.Application.Command.Book.ChangeBookSettingSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Book.ChangeBookSetting
import Owl.Application.Command.Env
import Owl.Application.Port.Book.ChangeBookSetting
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Support.AppFixtures


spec :: Spec
spec = describe "changeBookSetting" $ do
    it "renames the book" $ do
        s <- bookCreated
        c <-
            expectCommitted
                (changeBookSetting (envOn 2) s (ChangeBookSettingRequest (RenameBookTo "山田商店の帳簿") "名称の変更"))
        (bookName . bookContents <$> bookIdentity (committedState c)) `shouldBe` Just "山田商店の帳簿"
        responseBookName (committedResponse c) `shouldBe` "山田商店の帳簿"
    it "rejects an unsupported currency before reaching the domain" $ do
        s <- bookCreated
        requestErrors
            (changeBookSetting (envOn 2) s (ChangeBookSettingRequest (ChangeCurrencyTo "USD") "変更"))
            `shouldBe` [UnsupportedCurrencyCode "USD"]
    it "rejects an empty reason before reaching the domain" $ do
        s <- bookCreated
        requestErrors (changeBookSetting (envOn 2) s (ChangeBookSettingRequest (RenameBookTo "x") ""))
            `shouldBe` [EmptyReason "reason"]
    it "rejects changing the functional currency after the first posting through the domain (B2)" $ do
        sc <- scenario
        changeBookSetting (envOn 4) (scState sc) (ChangeBookSettingRequest (ChangeCurrencyTo "JPY") "変更")
            `shouldSatisfy` isRejected
