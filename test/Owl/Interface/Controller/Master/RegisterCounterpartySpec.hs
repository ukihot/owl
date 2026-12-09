-- | コントローラー：取引先の追加の入力欄からリクエストへの詰め替え（FR-MST-004）。
module Owl.Interface.Controller.Master.RegisterCounterpartySpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Port.Master.RegisterCounterparty
import Owl.Application.Port.Resolve.Input (CounterpartyRequest (..))
import Owl.Domain.Counterparty (CounterpartyRole (..))
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Controller.Master.RegisterCounterparty
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "registerCounterpartyRequest" $ do
    it "FR-MST-004 reads the filled fields into the request" $
        registerCounterpartyRequest
            ( filled
                (registerCounterpartyFields)
                [(RegisterCounterpartyName, "東京商事"), (RegisterCounterpartyRoles, "customer, supplier")]
            )
            `shouldBe` Right
                (RegisterCounterpartyRequest (CounterpartyRequest "東京商事" Nothing Nothing (Customer :| [Supplier])))
    it "FR-MST-004 offers one field for every part of the request" $
        map fst (registerCounterpartyFields) `shouldBe` [minBound .. maxBound]
    it "FR-MST-004 stops an unreadable field and names it" $
        registerCounterpartyRequest
            (filled (registerCounterpartyFields) [(RegisterCounterpartyRoles, "buyer")])
            `shouldBe` Left [FieldError RegisterCounterpartyRoles (NotOneOf ["customer", "supplier", "other"])]
