-- | コントローラー：科目の移動の入力欄からリクエストへの詰め替え（FR-ACC-003 FR-MST-002）。
module Owl.Interface.Controller.Chart.MoveAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.MoveAccount
import Owl.Interface.Controller.Chart.MoveAccount
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "moveAccountRequest" $ do
    it "FR-ACC-003 FR-MST-002 reads the filled fields into the request" $
        moveAccountRequest
            (filled (moveAccountFields "5112") [(MoveAccountNewParent, "50"), (MoveAccountReason, "原価に振替")])
            `shouldBe` Right (MoveAccountRequest "5112" "50" "原価に振替")
    it "FR-ACC-003 FR-MST-002 offers one field for every part of the request" $
        map fst (moveAccountFields "5112") `shouldBe` [minBound .. maxBound]
