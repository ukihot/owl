-- | 取引先の変更（FR-MST-004, MS3, AC-095）。
module Application.Command.Master.ChangeCounterpartySpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Master.ChangeCounterparty
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Master.ChangeCounterparty
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Application.Port.Resolve.Reference (resolveCounterparty, resolveFact)
import Application.Port.Transaction.RecordTransaction
    ( RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
import Domain.Book (bookCounterparties, bookFacts)
import Domain.Master.Counterparty (counterpartyContent, counterpartyName, findCounterparty)
import Support.AppFixtures

import Domain.Fact qualified as Fact


spec :: Spec
spec = describe "changeCounterparty" $ do
    it "MS3 changes the name while keeping the counterparty id" $ do
        (s, shown) <- withSupplier
        c <-
            expectCommitted
                ( changeCounterparty
                    (envOn 3)
                    s
                    (ChangeCounterpartyRequest shown supplierRequest {cpName = "キザイ商事株式会社"} "商号変更")
                )
        i <- expectResolved (resolveCounterparty (bookCounterparties s) shown)
        fmap
            (counterpartyName . counterpartyContent)
            (findCounterparty i (bookCounterparties (committedState c)))
            `shouldBe` Just "キザイ商事株式会社"
    it "AC-095 a recorded fact keeps referring to the renamed counterparty" $ do
        (s, shown) <- withSupplier
        i <- expectResolved (resolveCounterparty (bookCounterparties s) shown)
        recorded <- expectCommitted (recordTransaction (envOn 3) s purchase {rtCounterparty = Just "機材商事"})
        renamed <-
            expectCommitted
                ( changeCounterparty
                    (envOn 4)
                    (committedState recorded)
                    (ChangeCounterpartyRequest shown supplierRequest {cpName = "新商号"} "商号変更")
                )
        let
            s' = committedState renamed
        f <- expectResolved (resolveFact (bookFacts s') (responseFact (committedResponse recorded)))
        fmap
            (Fact.counterparty . Fact.revisionContent . Fact.currentRevision)
            (Fact.findFact f (bookFacts s'))
            `shouldBe` Just (Just i)
    it "reports an unknown counterparty and an empty reason at once" $ do
        (s, _) <- withSupplier
        requestErrors
            (changeCounterparty (envOn 3) s (ChangeCounterpartyRequest "CP-00000000" supplierRequest " "))
            `shouldBe` [UnknownReference "CP-00000000", EmptyReason "reason"]
    it "rejects an unchanged content through the domain" $ do
        (s, shown) <- withSupplier
        changeCounterparty (envOn 3) s (ChangeCounterpartyRequest shown supplierRequest "変更なし")
            `shouldSatisfy` isRejected
