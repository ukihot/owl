-- | 明細と仕訳明細の対応付けの解除（FR-REC-004）。
module Application.Command.Reconciliation.UnpairItemsSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Application.Command.Env
import Application.Command.Reconciliation.PairItems (pairItems)
import Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Application.Command.Reconciliation.UnpairItems
import Application.Port.Reconciliation.PairItems (PairItemsRequest (..))
import Application.Port.Reconciliation.StartReconciliation
    ( StartReconciliationRequest (..)
    , StartReconciliationResponse (..)
    )
import Application.Port.Reconciliation.UnpairItems
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Reconciliation qualified as Reconciliation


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


spec :: Spec
spec = describe "unpairItems" $ do
    it "FR-REC-004 removes a pair with the reason" $ do
        (ss, s, i) <- started
        p <-
            expectCommitted
                ( pairItems
                    (envOn 7)
                    s
                    (PairItemsRequest (refOf s i) (ssPaymentObservation ss) (ssPaymentLine ss) (Just "一致"))
                )
        let
            paired = committedState p
        c <-
            expectCommitted
                (unpairItems (envOn 8) paired (UnpairItemsRequest (refOf paired i) (ssPaymentObservation ss) "誤った対応"))
        ( Reconciliation.reconciliationPairs
                <$> Reconciliation.findReconciliation i (bookReconciliation (committedState c))
            )
            `shouldBe` Just []
    it "rejects an observation that is not paired through the domain" $ do
        (ss, s, i) <- started
        unpairItems (envOn 7) s (UnpairItemsRequest (refOf s i) (ssPaymentObservation ss) "誤り")
            `shouldSatisfy` isRejected
    it "reports an unknown reconciliation and an empty reason at once" $ do
        (ss, s, _) <- started
        requestErrors
            (unpairItems (envOn 7) s (UnpairItemsRequest "REC-00000000" (ssPaymentObservation ss) ""))
            `shouldBe` [UnknownReference "REC-00000000", EmptyReason "reason"]
