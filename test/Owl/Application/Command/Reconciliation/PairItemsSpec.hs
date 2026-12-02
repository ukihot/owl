-- | 明細と仕訳明細の対応付け（FR-REC-003, FR-REC-004）。
module Owl.Application.Command.Reconciliation.PairItemsSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Owl.Application.Command.Env
import Owl.Application.Command.Reconciliation.PairItems
import Owl.Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Owl.Application.Port.Reconciliation.PairItems
import Owl.Application.Port.Reconciliation.StartReconciliation
    ( StartReconciliationRequest (..)
    , StartReconciliationResponse (..)
    )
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


refOf :: BookState -> Reconciliation.ReconciliationId -> Text
refOf s = displayReconciliationIn (bookReconciliation s)


spec :: Spec
spec = describe "pairItems" $ do
    it "FR-REC-004 pairs an observation with a ledger line manually with the reason" $ do
        (ss, s, i) <- started
        c <-
            expectCommitted
                ( pairItems
                    (envOn 7)
                    s
                    (PairItemsRequest (refOf s i) (ssPaymentObservation ss) (ssPaymentLine ss) (Just "日付と金額が一致"))
                )
        ( map Reconciliation.pairBasis . Reconciliation.reconciliationPairs
                <$> Reconciliation.findReconciliation i (bookReconciliation (committedState c))
            )
            `shouldSatisfy` \case Just [Reconciliation.ManuallyPaired _] -> True; _ -> False
    it "FR-REC-003 rejects a trace pair without a unique traced candidate through the domain" $ do
        (ss, s, i) <- started
        pairItems
            (envOn 7)
            s
            (PairItemsRequest (refOf s i) (ssPaymentObservation ss) (ssPaymentLine ss) Nothing)
            `shouldSatisfy` isRejected
    it "rejects a line reference without a line number and an empty reason at once" $ do
        (ss, s, i) <- started
        let
            entry = fst (breakOnSlash (ssPaymentLine ss))
        requestErrors
            (pairItems (envOn 7) s (PairItemsRequest (refOf s i) (ssPaymentObservation ss) entry (Just "")))
            `shouldBe` [MalformedReference entry, EmptyReason "reason"]
    where
        breakOnSlash = T.breakOn "/"
