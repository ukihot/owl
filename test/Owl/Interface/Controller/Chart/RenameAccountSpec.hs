-- | コントローラー：科目の変更の入力欄からリクエストへの詰め替え（FR-ACC-003 FR-MST-002）。
module Owl.Interface.Controller.Chart.RenameAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.RenameAccount
import Owl.Interface.Controller.Chart.RenameAccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "renameAccountRequest" $ do
    it "FR-ACC-003 FR-MST-002 reads the filled fields into the request" $
        renameAccountRequest
            ( filled
                (renameAccountFields "5110" "5110" "消耗品費")
                [(RenameAccountNewName, "事務用品費"), (RenameAccountReason, "名称の見直し")]
            )
            `shouldBe` Right (RenameAccountRequest "5110" "5110" "事務用品費" "名称の見直し")
    it "FR-ACC-003 FR-MST-002 offers one field for every part of the request" $
        map fst (renameAccountFields "5110" "5110" "消耗品費") `shouldBe` [minBound .. maxBound]
