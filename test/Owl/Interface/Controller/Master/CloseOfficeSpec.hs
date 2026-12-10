-- | コントローラー：拠点の閉鎖の入力欄からリクエストへの詰め替え（FR-MST-001）。
module Owl.Interface.Controller.Master.CloseOfficeSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Owl.Application.Port.Master.CloseOffice
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Controller.Master.CloseOffice
import Support.AppFixtures (filled)


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "closeOfficeRequest" $ do
    it "FR-MST-001 reads the filled fields into the request" $
        closeOfficeRequest
            (filled (closeOfficeFields "OF-1" today) [(CloseOfficeSuccessor, "OF-2"), (CloseOfficeReason, "移転")])
            `shouldBe` Right (CloseOfficeRequest "OF-1" today (Just "OF-2") "移転")
    it "FR-MST-001 offers one field for every part of the request" $
        map fst (closeOfficeFields "OF-1" today) `shouldBe` [minBound .. maxBound]
    it "FR-MST-001 stops an unreadable field and names it" $
        closeOfficeRequest (filled (closeOfficeFields "OF-1" today) [(CloseOfficeClosedOn, "")])
            `shouldBe` Left [FieldError CloseOfficeClosedOn (Missing)]
