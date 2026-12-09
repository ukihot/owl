-- | コントローラー：科目の追加の入力欄からリクエストへの詰め替え（FR-ACC-001 FR-MST-002）。
module Owl.Interface.Controller.Chart.AddAccountSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Chart.AddAccount
import Owl.Interface.Controller.Chart.AddAccount
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "addAccountRequest" $ do
    it "FR-ACC-001 FR-MST-002 reads the filled fields into the request" $
        addAccountRequest
            (filled (addAccountFields "51") [(AddAccountCode, "5115"), (AddAccountName, "研修費")])
            `shouldBe` Right (AddAccountRequest "5115" "研修費" "51" True False False False)
    it "FR-ACC-001 FR-MST-002 offers one field for every part of the request" $
        map fst (addAccountFields "51") `shouldBe` [minBound .. maxBound]
    it "FR-ACC-001 FR-MST-002 stops an unreadable field and names it" $
        addAccountRequest (filled (addAccountFields "51") [(AddAccountPostable, "y")])
            `shouldBe` Left [FieldError AddAccountPostable (NotOneOf ["yes", "no"])]
