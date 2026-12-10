-- | コントローラー：主たる拠点の切替の入力欄からリクエストへの詰め替え（FR-MST-001）。
module Owl.Interface.Controller.Master.SetPrimaryOfficeSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Master.SetPrimaryOffice
import Owl.Interface.Controller.Master.SetPrimaryOffice
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "setPrimaryOfficeRequest" $ do
    it "FR-MST-001 reads the filled fields into the request" $
        setPrimaryOfficeRequest (filled (setPrimaryOfficeFields "OF-2") [(SetPrimaryOfficeReason, "移転")])
            `shouldBe` Right (SetPrimaryOfficeRequest "OF-2" "移転")
    it "FR-MST-001 offers one field for every part of the request" $
        map fst (setPrimaryOfficeFields "OF-2") `shouldBe` [minBound .. maxBound]
