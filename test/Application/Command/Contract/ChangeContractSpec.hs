-- | 契約の変更（FR-CTR-002）。
module Application.Command.Contract.ChangeContractSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.ChangeContract
import Application.Command.Contract.RegisterContract
import Application.Command.Env
import Application.Port.Contract.ChangeContract
import Application.Port.Contract.RegisterContract
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (bookContracts)
import Domain.Contract
    ( ContractInput (..)
    , ContractKind (..)
    , RenewalTerms (..)
    , contractContent
    , contractNoticeDays
    , findContract
    )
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
        , contractPayment = Nothing
        , contractNote = Nothing
        }


spec :: Spec
spec = describe "changeContract" $ do
    it "FR-CTR-002 changes a contract resolved by its short id, with a reason" $ do
        s <- bookCreated
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        let
            shown = responseContract (committedResponse registered)
        changed <-
            expectCommitted
                ( changeContract
                    (envOn 3)
                    (committedState registered)
                    (ChangeContractRequest shown lease {contractNoticeDays = 60} "申出期限の訂正")
                )
        let
            contracts = bookContracts (committedState changed)
            found =
                either (const Nothing) (`findContract` contracts) (resolveContract contracts shown)
        fmap (contractNoticeDays . contractContent) found `shouldBe` Just 60
    it "rejects an unknown short id and a blank reason" $ do
        s <- bookCreated
        requestErrors (changeContract (envOn 2) s (ChangeContractRequest "nope" lease "理由"))
            `shouldSatisfy` (not . null)
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        changeContract
            (envOn 3)
            (committedState registered)
            (ChangeContractRequest (responseContract (committedResponse registered)) lease " ")
            `shouldSatisfy` (not . null . requestErrors)
