-- | コントローラー：拠点の追加の入力欄からリクエストへの詰め替え（FR-MST-001）。
module Owl.Interface.Controller.Master.RegisterOfficeSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Owl.Application.Port.Master.RegisterOffice
import Owl.Application.Port.Resolve.Input (OfficeRequest (..))
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Controller.Master.RegisterOffice
import Support.AppFixtures (filled)


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "registerOfficeRequest" $ do
    it "FR-MST-001 reads the filled fields into the request" $
        registerOfficeRequest
            (filled (registerOfficeFields today) [(RegisterOfficeName, "倉庫"), (RegisterOfficeAddress, "東京都")])
            `shouldBe` Right (RegisterOfficeRequest (OfficeRequest "倉庫" Nothing "東京都" today))
    it "FR-MST-001 offers one field for every part of the request" $
        map fst (registerOfficeFields today) `shouldBe` [minBound .. maxBound]
    it "FR-MST-001 stops an unreadable field and names it" $
        registerOfficeRequest (filled (registerOfficeFields today) [(RegisterOfficeOpenedOn, "2027-02-30")])
            `shouldBe` Left [FieldError RegisterOfficeOpenedOn (NotADate)]
