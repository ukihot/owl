-- | コントローラー：補助科目の使用停止の入力欄からリクエストへの詰め替え（FR-MST-003 AC-096）。
module Owl.Interface.Controller.Chart.DeactivateSubaccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.DeactivateSubaccount
import Owl.Interface.Controller.Chart.DeactivateSubaccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "deactivateSubaccountRequest" $ do
    it "FR-MST-003 AC-096 reads the filled fields into the request" $
        deactivateSubaccountRequest
            (filled (deactivateSubaccountFields "1012" "01") [(DeactivateSubaccountReason, "解約")])
            `shouldBe` Right (DeactivateSubaccountRequest "1012" "01" "解約")
    it "FR-MST-003 AC-096 offers one field for every part of the request" $
        map fst (deactivateSubaccountFields "1012" "01") `shouldBe` [minBound .. maxBound]
