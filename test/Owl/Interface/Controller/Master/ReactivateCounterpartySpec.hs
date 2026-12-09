-- | コントローラー：取引先の使用再開の入力欄からリクエストへの詰め替え（FR-MST-004 AC-096）。
module Owl.Interface.Controller.Master.ReactivateCounterpartySpec (spec) where

import Test.Hspec

import Owl.Application.Port.Master.ReactivateCounterparty
import Owl.Interface.Controller.Master.ReactivateCounterparty
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "reactivateCounterpartyRequest" $ do
    it "FR-MST-004 AC-096 reads the filled fields into the request" $
        reactivateCounterpartyRequest
            (filled (reactivateCounterpartyFields "CP-1") [(ReactivateCounterpartyReason, "取引終了")])
            `shouldBe` Right (ReactivateCounterpartyRequest "CP-1" "取引終了")
    it "FR-MST-004 AC-096 offers one field for every part of the request" $
        map fst (reactivateCounterpartyFields "CP-1") `shouldBe` [minBound .. maxBound]
