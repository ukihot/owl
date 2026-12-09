-- | コントローラー：科目の使用再開の入力欄からリクエストへの詰め替え（FR-ACC-004 AC-096）。
module Owl.Interface.Controller.Chart.ReactivateAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.ReactivateAccount
import Owl.Interface.Controller.Chart.ReactivateAccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "reactivateAccountRequest" $ do
    it "FR-ACC-004 AC-096 reads the filled fields into the request" $
        reactivateAccountRequest
            (filled (reactivateAccountFields "5199") [(ReactivateAccountReason, "使わない")])
            `shouldBe` Right (ReactivateAccountRequest "5199" "使わない")
    it "FR-ACC-004 AC-096 offers one field for every part of the request" $
        map fst (reactivateAccountFields "5199") `shouldBe` [minBound .. maxBound]
