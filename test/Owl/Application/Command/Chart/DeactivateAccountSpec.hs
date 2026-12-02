-- | 勘定科目の無効化（FR-ACC-004, A6）。
module Owl.Application.Command.Chart.DeactivateAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Chart.DeactivateAccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.DeactivateAccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (AccountStatus (..), findAccountByCode, status)
import Support.AppFixtures


spec :: Spec
spec = describe "deactivateAccount" $ do
    it "deactivates an unused account with the reason" $ do
        s <- bookCreated
        c <- expectCommitted (deactivateAccount (envOn 2) s (DeactivateAccountRequest "5199" "使わない"))
        (status <$> findAccountByCode "5199" (bookChart (committedState c)))
            `shouldSatisfy` \case Just (Inactive _) -> True; _ -> False
    it "rejects an account with a balance through the domain (A6)" $ do
        sc <- scenario
        deactivateAccount (envOn 4) (scState sc) (DeactivateAccountRequest "1111" "使わない")
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        s <- bookCreated
        requestErrors (deactivateAccount (envOn 2) s (DeactivateAccountRequest "5199" ""))
            `shouldBe` [EmptyReason "reason"]
