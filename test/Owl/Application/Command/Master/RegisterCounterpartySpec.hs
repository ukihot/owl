-- | 取引先の登録（FR-MST-004, MS7）。
module Owl.Application.Command.Master.RegisterCounterpartySpec (spec) where

import Test.Hspec

import Owl.Application.Command.Master.RegisterCounterparty
import Owl.Application.Port.Master.RegisterCounterparty
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (CounterpartyRequest (..))
import Owl.Application.Port.Resolve.Reference (resolveCounterparty)
import Owl.Domain.Book (bookCounterparties)
import Owl.Domain.Counterparty
    ( counterpartyContent
    , counterpartyName
    , counterpartyRegistration
    , findCounterparty
    , isActive
    , registrationNumberText
    )
import Support.AppFixtures


spec :: Spec
spec = describe "registerCounterparty" $ do
    it "FR-MST-004 registers an active counterparty with the registration number" $ do
        (s, shown) <- withSupplier
        i <- expectResolved (resolveCounterparty (bookCounterparties s) shown)
        let
            found = findCounterparty i (bookCounterparties s)
        fmap isActive found `shouldBe` Just True
        fmap (counterpartyName . counterpartyContent) found `shouldBe` Just "機材商事"
        fmap (fmap registrationNumberText . counterpartyRegistration . counterpartyContent) found
            `shouldBe` Just (Just "T1234567890123")
    it "MS7 rejects a malformed registration number before reaching the domain" $ do
        s <- bookCreated
        requestErrors
            ( registerCounterparty
                (envOn 2)
                s
                (RegisterCounterpartyRequest supplierRequest {cpRegistrationNumber = Just "T123"})
            )
            `shouldBe` [InvalidRegistrationNumber "T123"]
    it "rejects a blank name through the domain" $ do
        s <- bookCreated
        registerCounterparty (envOn 2) s (RegisterCounterpartyRequest supplierRequest {cpName = " "})
            `shouldSatisfy` isRejected
