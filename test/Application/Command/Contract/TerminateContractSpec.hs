-- | 契約の解約（FR-CTR-002）。
module Application.Command.Contract.TerminateContractSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.RegisterContract
import Application.Command.Contract.TerminateContract
import Application.Command.Env
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.TerminateContract
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book (bookContracts)
import Domain.Contract
    ( ContractInput (..)
    , ContractKind (..)
    , RenewalTerms (..)
    , findContract
    , isActiveOn
    , terminatedOn
    )
import Support.AppFixtures


lease :: ContractInput
lease =
    ContractInput {
        contractTitle = "事務所の賃貸借"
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
spec = describe "terminateContract" $ do
    it "CT4 FR-CTR-002 terminates a contract resolved by its short id, keeping the record" $ do
        s <- bookCreated
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        let
            shown = responseContract (committedResponse registered)
        terminated <-
            expectCommitted
                ( terminateContract
                    (envOn 3)
                    (committedState registered)
                    (TerminateContractRequest shown (fromGregorian 2027 12 31) "移転のため解約")
                )
        let
            contracts = bookContracts (committedState terminated)
            found =
                either (const Nothing) (`findContract` contracts) (resolveContract contracts shown)
        fmap terminatedOn found `shouldBe` Just (Just (fromGregorian 2027 12 31))
        fmap (isActiveOn (fromGregorian 2027 12 30)) found `shouldBe` Just True
        fmap (isActiveOn (fromGregorian 2027 12 31)) found `shouldBe` Just False
    it "CT4 rejects terminating twice" $ do
        s <- bookCreated
        registered <-
            expectCommitted (registerContract (envOn 2) s (RegisterContractRequest lease))
        let
            shown = responseContract (committedResponse registered)
            request = TerminateContractRequest shown (fromGregorian 2027 12 31) "移転のため解約"
        terminated <-
            expectCommitted (terminateContract (envOn 3) (committedState registered) request)
        terminateContract (envOn 4) (committedState terminated) request
            `shouldSatisfy` isRejected
