-- | コントローラー：科目の使用停止の入力欄からリクエストへの詰め替え（FR-ACC-004 AC-096）。
module Owl.Interface.Controller.Chart.DeactivateAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.DeactivateAccount
import Owl.Interface.Controller.Chart.DeactivateAccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "deactivateAccountRequest" $ do
    it "FR-ACC-004 AC-096 reads the filled fields into the request" $
        deactivateAccountRequest
            (filled (deactivateAccountFields "5199") [(DeactivateAccountReason, "使わない")])
            `shouldBe` Right (DeactivateAccountRequest "5199" "使わない")
    it "FR-ACC-004 AC-096 offers one field for every part of the request" $
        map fst (deactivateAccountFields "5199") `shouldBe` [minBound .. maxBound]
