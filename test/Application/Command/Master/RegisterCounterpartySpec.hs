-- | 取引先の登録（FR-MST-004, MS7）。
module Application.Command.Master.RegisterCounterpartySpec (spec) where

import Test.Hspec

import Application.Command.Master.RegisterCounterparty
import Application.Port.Master.RegisterCounterparty
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Application.Port.Resolve.Reference (resolveCounterparty)
import Domain.Book (bookCounterparties)
import Domain.Master.Counterparty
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
