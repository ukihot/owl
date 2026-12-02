-- | 勘定科目の名称・コードの変更（FR-ACC-003, A4）。
module Owl.Application.Command.Chart.RenameAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Chart.RenameAccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.RenameAccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (accountId, findAccountByCode, name)
import Support.AppFixtures


spec :: Spec
spec = describe "renameAccount" $ do
    it "renames code and name while keeping the account id (A4)" $ do
        s <- bookCreated
        c <-
            expectCommitted (renameAccount (envOn 2) s (RenameAccountRequest "5110" "5120" "事務用品費" "名称の整理"))
        let
            chart = bookChart (committedState c)
        (accountId <$> findAccountByCode "5120" chart)
            `shouldBe` (accountId <$> findAccountByCode "5110" (bookChart s))
        (name <$> findAccountByCode "5120" chart) `shouldBe` Just "事務用品費"
        findAccountByCode "5110" chart `shouldBe` Nothing
    it "reports an unknown account and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (renameAccount (envOn 2) s (RenameAccountRequest "9999" "9998" "x" " "))
            `shouldBe` [UnknownAccountCode "9999", EmptyReason "reason"]
    it "rejects a code already used by another account through the domain (A1)" $ do
        s <- bookCreated
        renameAccount (envOn 2) s (RenameAccountRequest "5110" "5111" "x" "整理") `shouldSatisfy` isRejected
