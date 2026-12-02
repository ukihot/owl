-- | 口座照合の開始（FR-REC-001, FR-REC-002）。
module Owl.Application.Command.Reconciliation.StartReconciliationSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reconciliation.StartReconciliation
import Owl.Application.Port.Reconciliation.StartReconciliation
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Reconciliation qualified as Reconciliation


startRequest :: StatementScenario -> StartReconciliationRequest
startRequest ss =
    StartReconciliationRequest
        "1012"
        [ssImport ss]
        (read "2027-02-01", read "2027-02-28")
        Nothing
        Nothing


-- | 照合を開始した帳簿と、照合の正式な ID。
started :: IO (StatementScenario, BookState, Reconciliation.ReconciliationId)
started = do
    ss <- statementScenario
    c <- expectCommitted (startReconciliation (envOn 6) (ssState ss) (startRequest ss))
    i <-
        expectResolved
            ( resolveReconciliation
                (bookReconciliation (committedState c))
                (responseReconciliation (committedResponse c))
            )
    pure (ss, committedState c, i)


spec :: Spec
spec = describe "startReconciliation" $ do
    it "FR-REC-001 starts a draft reconciliation of the account over the statement" $ do
        (_, s, i) <- started
        let
            rec = Reconciliation.findReconciliation i (bookReconciliation s)
        (Reconciliation.reconciliationStatus <$> rec) `shouldBe` Just Reconciliation.ReconciliationDraft
        (Reconciliation.reconciliationPairs <$> rec) `shouldBe` Just []
    it "reports an unknown account, an unknown import and an invalid period at once" $ do
        ss <- statementScenario
        requestErrors
            ( startReconciliation
                (envOn 6)
                (ssState ss)
                ( StartReconciliationRequest
                    "9999"
                    ["IMP-00000000"]
                    (read "2027-03-01", read "2027-02-01")
                    Nothing
                    Nothing
                )
            )
            `shouldBe` [ UnknownAccountCode "9999"
                       , UnknownReference "IMP-00000000"
                       , InvalidDateRange (read "2027-03-01") (read "2027-02-01")
                       ]
    it "rejects an unknown evidence for the statement balance before reaching the domain" $ do
        ss <- statementScenario
        requestErrors
            ( startReconciliation
                (envOn 6)
                (ssState ss)
                (startRequest ss)
                    { stBalance = Just (StatementBalanceRequest (read "2027-02-28") 940001 "EVD-00000000")
                    }
            )
            `shouldBe` [UnknownReference "EVD-00000000"]
    it "rejects an account that is not reconcilable through the domain" $ do
        ss <- statementScenario
        startReconciliation (envOn 6) (ssState ss) (startRequest ss) {stAccount = "1111"}
            `shouldSatisfy` isRejected
