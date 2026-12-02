-- | 口座照合の確定（FR-REC-006, FR-REC-007）。
module Owl.Application.Command.Reconciliation.ConfirmReconciliationSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reconciliation.ConfirmReconciliation
import Owl.Application.Command.Reconciliation.JustifyDifference (justifyDifference)
import Owl.Application.Command.Reconciliation.PairItems (pairItems)
import Owl.Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Owl.Application.Port.Reconciliation.ConfirmReconciliation
import Owl.Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceRequest (..))
import Owl.Application.Port.Reconciliation.PairItems (PairItemsRequest (..))
import Owl.Application.Port.Reconciliation.StartReconciliation
    ( StartReconciliationRequest (..)
    , StartReconciliationResponse (..)
    )
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Reconciliation (DifferenceKind (..))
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


refOf :: BookState -> Reconciliation.ReconciliationId -> Text
refOf s = displayReconciliationIn (bookReconciliation s)


-- | 支払を対応付け、利息を説明した照合。
prepared :: IO (StatementScenario, BookState, Reconciliation.ReconciliationId)
prepared = do
    (ss, s, i) <- started
    p <-
        expectCommitted
            ( pairItems
                (envOn 7)
                s
                (PairItemsRequest (refOf s i) (ssPaymentObservation ss) (ssPaymentLine ss) (Just "一致"))
            )
    j <-
        expectCommitted
            ( justifyDifference
                (envOn 8)
                (committedState p)
                ( JustifyDifferenceRequest
                    (refOf (committedState p) i)
                    (ssInterestObservation ss)
                    TimingDifference
                    "利息は月末に記帳"
                )
            )
    pure (ss, committedState j, i)


spec :: Spec
spec = describe "confirmReconciliation" $ do
    it "FR-REC-006 confirms by the user and answers with the ledger balance and the remaining items" $ do
        (_, s, i) <- prepared
        c <- expectCommitted (confirmReconciliation (envOn 9) s (ConfirmReconciliationRequest (refOf s i)))
        let
            response = committedResponse c
        ( Reconciliation.reconciliationStatus
                <$> Reconciliation.findReconciliation i (bookReconciliation (committedState c))
            )
            `shouldSatisfy` \case
                Just (Reconciliation.ReconciliationConfirmedStatus actor _) -> actor == envActor (envOn 9)
                _ -> False
        responseUnmatchedLines response `shouldBe` []
        responseConfirmedReconciliation response `shouldBe` refOf (committedState c) i
    it "rejects confirming twice through the domain" $ do
        (_, s, i) <- prepared
        c <- expectCommitted (confirmReconciliation (envOn 9) s (ConfirmReconciliationRequest (refOf s i)))
        let
            later = committedState c
        confirmReconciliation (envOn 10) later (ConfirmReconciliationRequest (refOf later i))
            `shouldSatisfy` isRejected
