-- | 証憑と取引先マスタの関連付け（FR-MST-004, MS4）。
module Application.Command.Evidence.ChangeEvidenceCounterpartySpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Evidence.ChangeEvidenceCounterparty
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Evidence.ChangeEvidenceCounterparty
import Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (resolveCounterparty, resolveEvidence)
import Domain.Book (bookCounterparties, bookEvidence)
import Support.AppFixtures

import Domain.Evidence qualified as Evidence


spec :: Spec
spec = describe "changeEvidenceCounterparty" $ do
    it "FR-MST-004 links the evidence to the counterparty" $ do
        (s, party) <- withSupplier
        e <- expectCommitted (registerEvidence (envOn 3) s (evidenceRequest 'a'))
        let
            shown = responseEvidence (committedResponse e)
        c <-
            expectCommitted
                ( changeEvidenceCounterparty
                    (envOn 4)
                    (committedState e)
                    (ChangeEvidenceCounterpartyRequest shown (Just party) "請求元")
                )
        i <- expectResolved (resolveEvidence (bookEvidence (committedState c)) shown)
        p <- expectResolved (resolveCounterparty (bookCounterparties s) party)
        fmap Evidence.evidenceCounterparty (Evidence.findEvidence i (bookEvidence (committedState c)))
            `shouldBe` Just (Just p)
    it "reports an unknown evidence, an unknown counterparty and an empty reason at once" $ do
        (s, _) <- withSupplier
        requestErrors
            ( changeEvidenceCounterparty
                (envOn 3)
                s
                (ChangeEvidenceCounterpartyRequest "EVD-00000000" (Just "CP-00000000") " ")
            )
            `shouldBe` [UnknownReference "EVD-00000000", UnknownReference "CP-00000000", EmptyReason "reason"]
    it "rejects an unchanged link through the domain" $ do
        (s, _) <- withSupplier
        e <- expectCommitted (registerEvidence (envOn 3) s (evidenceRequest 'a'))
        changeEvidenceCounterparty
            (envOn 4)
            (committedState e)
            (ChangeEvidenceCounterpartyRequest (responseEvidence (committedResponse e)) Nothing "外す")
            `shouldSatisfy` isRejected
