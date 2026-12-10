-- | コントローラー：仕訳の取消の入力欄からリクエストへの詰め替え（FR-COR-001, J10）。
module Interface.Controller.Journal.ReverseJournalSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Application.Port.Journal.ReverseJournal
import Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Interface.Controller.Journal.ReverseJournal
import Support.AppFixtures (filled)


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "reversalRequest" $ do
    it "FR-COR-001 reverses the chosen entry without cancelling clearings unless asked" $ do
        reversalRequest (filled (reversalFields "JE-1234" today) [(ReversalReasonField, "金額の誤り")])
            `shouldBe` Right (ReverseJournalRequest "JE-1234" today "金額の誤り" False)
        rvCancelClearings
            <$> reversalRequest
                (filled (reversalFields "JE-1234" today) [(ReversalReasonField, "x"), (CancelClearingsField, "yes")])
            `shouldBe` Right True
    it "J10 does not treat an unreadable answer as consent to cancel clearings" $
        reversalRequest (filled (reversalFields "JE-1234" today) [(CancelClearingsField, "y")])
            `shouldBe` Left [FieldError CancelClearingsField (NotOneOf ["yes", "no"])]
