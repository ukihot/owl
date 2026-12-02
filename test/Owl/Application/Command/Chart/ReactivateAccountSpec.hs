-- | 勘定科目の再有効化。
module Owl.Application.Command.Chart.ReactivateAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Owl.Application.Command.Chart.ReactivateAccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.DeactivateAccount (DeactivateAccountRequest (..))
import Owl.Application.Port.Chart.ReactivateAccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (AccountStatus (..), findAccountByCode, status)
import Support.AppFixtures


spec :: Spec
spec = describe "reactivateAccount" $ do
    it "reactivates an inactive account" $ do
        s <- bookCreated
        d <- expectCommitted (deactivateAccount (envOn 2) s (DeactivateAccountRequest "5199" "使わない"))
        c <-
            expectCommitted
                (reactivateAccount (envOn 3) (committedState d) (ReactivateAccountRequest "5199" "再び使う"))
        (status <$> findAccountByCode "5199" (bookChart (committedState c))) `shouldBe` Just Active
    it "rejects an active account through the domain" $ do
        s <- bookCreated
        reactivateAccount (envOn 2) s (ReactivateAccountRequest "5199" "再び使う") `shouldSatisfy` isRejected
    it "rejects an unknown account before reaching the domain" $ do
        s <- bookCreated
        requestErrors (reactivateAccount (envOn 2) s (ReactivateAccountRequest "9999" "再び使う"))
            `shouldBe` [UnknownAccountCode "9999"]
