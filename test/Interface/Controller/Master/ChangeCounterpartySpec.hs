-- | コントローラー：取引先の変更の入力欄からリクエストへの詰め替え（FR-MST-004 AC-095）。
module Interface.Controller.Master.ChangeCounterpartySpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Application.Port.Master.ChangeCounterparty
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Domain.Master.Counterparty (CounterpartyRole (..))
import Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Interface.Controller.Master.ChangeCounterparty
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "changeCounterpartyRequest" $ do
    it "FR-MST-004 AC-095 reads the filled fields into the request" $
        changeCounterpartyRequest
            ( filled
                (changeCounterpartyFields "CP-1" "東京商事" (Just "トウキョウショウジ") Nothing [Supplier])
                [(ChangeCounterpartyName, "東京商事株式会社"), (ChangeCounterpartyReason, "商号変更")]
            )
            `shouldBe` Right
                ( ChangeCounterpartyRequest
                    "CP-1"
                    (CounterpartyRequest "東京商事株式会社" (Just "トウキョウショウジ") Nothing (Supplier :| []))
                    "商号変更"
                )
    it "FR-MST-004 AC-095 offers one field for every part of the request" $
        map fst (changeCounterpartyFields "CP-1" "東京商事" (Just "トウキョウショウジ") Nothing [Supplier])
            `shouldBe` [minBound .. maxBound]
    it "FR-MST-004 AC-095 stops an unreadable field and names it" $
        changeCounterpartyRequest
            ( filled
                (changeCounterpartyFields "CP-1" "東京商事" (Just "トウキョウショウジ") Nothing [Supplier])
                [(ChangeCounterpartyRoles, "")]
            )
            `shouldBe` Left [FieldError ChangeCounterpartyRoles (Missing)]
