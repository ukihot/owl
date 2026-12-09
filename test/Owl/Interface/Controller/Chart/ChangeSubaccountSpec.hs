-- | コントローラー：補助科目の変更の入力欄からリクエストへの詰め替え（FR-MST-003）。
module Owl.Interface.Controller.Chart.ChangeSubaccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.ChangeSubaccount
import Owl.Interface.Controller.Chart.ChangeSubaccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "changeSubaccountRequest" $ do
    it "FR-MST-003 reads the filled fields into the request" $
        changeSubaccountRequest
            ( filled
                (changeSubaccountFields "1012" "01" "01" "みどり銀行")
                [(ChangeSubaccountNewName, "みどり銀行 本店"), (ChangeSubaccountReason, "支店名")]
            )
            `shouldBe` Right (ChangeSubaccountRequest "1012" "01" "01" "みどり銀行 本店" "支店名")
    it "FR-MST-003 offers one field for every part of the request" $
        map fst (changeSubaccountFields "1012" "01" "01" "みどり銀行") `shouldBe` [minBound .. maxBound]
