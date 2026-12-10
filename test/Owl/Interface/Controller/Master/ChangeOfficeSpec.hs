-- | コントローラー：拠点の変更の入力欄からリクエストへの詰め替え（FR-MST-001）。
module Owl.Interface.Controller.Master.ChangeOfficeSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Owl.Application.Port.Master.ChangeOffice
import Owl.Application.Port.Resolve.Input (OfficeRequest (..))
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Controller.Master.ChangeOffice
import Support.AppFixtures (filled)


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "changeOfficeRequest" $ do
    it "FR-MST-001 reads the filled fields into the request" $
        changeOfficeRequest
            ( filled
                (changeOfficeFields "OF-1" "本店" (Just "100-0001") "東京都" today)
                [(ChangeOfficeName, "本社"), (ChangeOfficeReason, "名称の変更")]
            )
            `shouldBe` Right (ChangeOfficeRequest "OF-1" (OfficeRequest "本社" (Just "100-0001") "東京都" today) "名称の変更")
    it "FR-MST-001 offers one field for every part of the request" $
        map fst (changeOfficeFields "OF-1" "本店" (Just "100-0001") "東京都" today)
            `shouldBe` [minBound .. maxBound]
    it "FR-MST-001 stops an unreadable field and names it" $
        changeOfficeRequest
            ( filled
                (changeOfficeFields "OF-1" "本店" (Just "100-0001") "東京都" today)
                [(ChangeOfficeOpenedOn, "someday")]
            )
            `shouldBe` Left [FieldError ChangeOfficeOpenedOn (NotADate)]
