-- | 勘定科目の追加（FR-ACC-001, FR-ACC-002）。
module Owl.Application.Command.Chart.AddAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Chart.AddAccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.AddAccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (accountId, findAccountByCode, parent, postable)
import Support.AppFixtures


request :: AddAccountRequest
request = AddAccountRequest "5120" "事務用品費" "51" True False False False


spec :: Spec
spec = describe "addAccount" $ do
    it "adds a postable account under the aggregate addressed by its code" $ do
        s <- bookCreated
        c <- expectCommitted (addAccount (envOn 2) s request)
        let
            chart = bookChart (committedState c)
        (postable <$> findAccountByCode "5120" chart) `shouldBe` Just True
        (parent =<< findAccountByCode "5120" chart) `shouldBe` (accountId <$> findAccountByCode "51" chart)
        responseAccountCode (committedResponse c) `shouldBe` "5120"
    it "rejects an unknown parent code before reaching the domain" $ do
        s <- bookCreated
        requestErrors (addAccount (envOn 2) s request {aaParent = "59"})
            `shouldBe` [UnknownAccountCode "59"]
    it "rejects a duplicate code through the domain (A1)" $ do
        s <- bookCreated
        addAccount (envOn 2) s request {aaCode = "5110"} `shouldSatisfy` isRejected
    it "rejects a child under a postable account through the domain (A3)" $ do
        s <- bookCreated
        addAccount (envOn 2) s request {aaParent = "5110"} `shouldSatisfy` isRejected
