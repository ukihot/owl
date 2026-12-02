-- | 勘定科目の親の付替え（FR-ACC-003, A5）。
module Owl.Application.Command.Chart.MoveAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Chart.AddAccount (addAccount)
import Owl.Application.Command.Chart.MoveAccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Owl.Application.Port.Chart.MoveAccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (accountId, findAccountByCode, parent)
import Support.AppFixtures


spec :: Spec
spec = describe "moveAccount" $ do
    it "moves an account under another aggregate of the same type" $ do
        s <- bookCreated
        g <-
            expectCommitted (addAccount (envOn 2) s (AddAccountRequest "52x" "管理費" "5" False False False False))
        c <-
            expectCommitted
                (moveAccount (envOn 3) (committedState g) (MoveAccountRequest "5110" "52x" "表示区分の変更"))
        let
            chart = bookChart (committedState c)
        (parent =<< findAccountByCode "5110" chart) `shouldBe` (accountId <$> findAccountByCode "52x" chart)
    it "rejects an unknown new parent before reaching the domain" $ do
        s <- bookCreated
        requestErrors (moveAccount (envOn 2) s (MoveAccountRequest "5110" "59" "変更"))
            `shouldBe` [UnknownAccountCode "59"]
    it "rejects moving across account types through the domain (A5)" $ do
        s <- bookCreated
        moveAccount (envOn 2) s (MoveAccountRequest "5110" "10" "変更") `shouldSatisfy` isRejected
