-- | コントローラー：取引先の使用停止の入力欄からリクエストへの詰め替え（FR-MST-004 AC-096）。
module Owl.Interface.Controller.Master.DeactivateCounterpartySpec (spec) where

import Test.Hspec

import Owl.Application.Port.Master.DeactivateCounterparty
import Owl.Interface.Controller.Master.DeactivateCounterparty
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "deactivateCounterpartyRequest" $ do
    it "FR-MST-004 AC-096 reads the filled fields into the request" $
        deactivateCounterpartyRequest
            (filled (deactivateCounterpartyFields "CP-1") [(DeactivateCounterpartyReason, "取引終了")])
            `shouldBe` Right (DeactivateCounterpartyRequest "CP-1" "取引終了")
    it "FR-MST-004 AC-096 offers one field for every part of the request" $
        map fst (deactivateCounterpartyFields "CP-1") `shouldBe` [minBound .. maxBound]
