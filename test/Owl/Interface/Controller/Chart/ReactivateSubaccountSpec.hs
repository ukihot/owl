-- | コントローラー：補助科目の使用再開の入力欄からリクエストへの詰め替え（FR-MST-003 AC-096）。
module Owl.Interface.Controller.Chart.ReactivateSubaccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.ReactivateSubaccount
import Owl.Interface.Controller.Chart.ReactivateSubaccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "reactivateSubaccountRequest" $ do
    it "FR-MST-003 AC-096 reads the filled fields into the request" $
        reactivateSubaccountRequest
            (filled (reactivateSubaccountFields "1012" "01") [(ReactivateSubaccountReason, "解約")])
            `shouldBe` Right (ReactivateSubaccountRequest "1012" "01" "解約")
    it "FR-MST-003 AC-096 offers one field for every part of the request" $
        map fst (reactivateSubaccountFields "1012" "01") `shouldBe` [minBound .. maxBound]
