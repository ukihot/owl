-- | コントローラー：補助科目の追加の入力欄からリクエストへの詰め替え（FR-MST-003）。
module Owl.Interface.Controller.Chart.AddSubaccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.AddSubaccount
import Owl.Interface.Controller.Chart.AddSubaccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "addSubaccountRequest" $ do
    it "FR-MST-003 reads the filled fields into the request" $
        addSubaccountRequest
            (filled (addSubaccountFields "1012") [(AddSubaccountCode, "01"), (AddSubaccountName, "みどり銀行")])
            `shouldBe` Right (AddSubaccountRequest "1012" "01" "みどり銀行")
    it "FR-MST-003 offers one field for every part of the request" $
        map fst (addSubaccountFields "1012") `shouldBe` [minBound .. maxBound]
