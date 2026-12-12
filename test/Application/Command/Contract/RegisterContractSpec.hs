-- | 契約の登録（FR-CTR-001）。
module Application.Command.Contract.RegisterContractSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Port.Contract.RegisterContract
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (bookContracts)
import Domain.Contract
    ( BillingCycle (..)
    , ContractInput (..)
    , ContractKind (..)
    , PaymentTerms (..)
    , RenewalTerms (..)
    , contractContent
    , contractTitle
    , findContract
    )
import Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures


lease :: ContractInput
lease =
    ContractInput
        { contractTitle = "事務所の賃貸借"
        , contractKind = LeaseContract
        , contractCounterparty = Nothing
        , contractStartsOn = fromGregorian 2026 4 1
        , contractEndsOn = Just (fromGregorian 2028 3 31)
        , contractRenewal = AutoRenewal 24
        , contractNoticeDays = 90
        , contractPayment =
            Just (PaymentTerms (Money JPY 120000) (BillingCycle 1) (fromGregorian 2026 4 30))
        , contractNote = Nothing
        }


spec :: Spec
spec = describe "registerContract" $ do
    it "FR-CTR-001 registers a contract and responds with a resolvable id" $ do
        s <- bookCreated
        c <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        let
            contracts = bookContracts (committedState c)
            found =
                either
                    (const Nothing)
                    (`findContract` contracts)
                    (resolveContract contracts (responseContract (committedResponse c)))
        fmap (contractTitle . contractContent) found `shouldBe` Just "事務所の賃貸借"
    it "CT1 rejects a blank title through the domain" $ do
        s <- bookCreated
        registerContract (envOn 2) s (RegisterContractRequest lease {contractTitle = " "})
            `shouldSatisfy` isRejected
