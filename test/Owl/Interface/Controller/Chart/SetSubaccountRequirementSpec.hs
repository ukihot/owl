-- | コントローラー：補助科目の指定の入力欄からリクエストへの詰め替え（FR-MST-003）。
module Owl.Interface.Controller.Chart.SetSubaccountRequirementSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.SetSubaccountRequirement
import Owl.Interface.Controller.Chart.SetSubaccountRequirement
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "setSubaccountRequirementRequest" $ do
    it "FR-MST-003 reads the filled fields into the request" $
        setSubaccountRequirementRequest
            ( filled
                (setSubaccountRequirementFields "1012" False)
                [(SetSubaccountRequirementRequired, "yes"), (SetSubaccountRequirementReason, "口座ごとに管理")]
            )
            `shouldBe` Right (SetSubaccountRequirementRequest "1012" True "口座ごとに管理")
    it "FR-MST-003 offers one field for every part of the request" $
        map fst (setSubaccountRequirementFields "1012" False) `shouldBe` [minBound .. maxBound]
    it "FR-MST-003 stops an unreadable field and names it" $
        setSubaccountRequirementRequest
            (filled (setSubaccountRequirementFields "1012" False) [(SetSubaccountRequirementRequired, "maybe")])
            `shouldBe` Left [FieldError SetSubaccountRequirementRequired (NotOneOf ["yes", "no"])]
