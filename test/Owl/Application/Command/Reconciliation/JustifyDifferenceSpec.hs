-- | 照合差異の説明（FR-REC-005）。
module Owl.Application.Command.Reconciliation.JustifyDifferenceSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reconciliation.JustifyDifference
import Owl.Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Owl.Application.Port.Reconciliation.JustifyDifference
import Owl.Application.Port.Reconciliation.StartReconciliation
    ( StartReconciliationRequest (..)
    , StartReconciliationResponse (..)
    )
import Owl.Application.Port.Resolve.Error (RequestError (..))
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


spec :: Spec
spec = describe "justifyDifference" $ do
    it "FR-REC-005 explains an unmatched observation with the kind and the reason" $ do
        (ss, s, i) <- started
        c <-
            expectCommitted
                ( justifyDifference
                    (envOn 7)
                    s
                    (JustifyDifferenceRequest (refOf s i) (ssInterestObservation ss) TimingDifference "利息は月末に記帳")
                )
        let
            later = committedState c
        observation <- expectResolved (resolveObservation (bookIngestion later) (ssInterestObservation ss))
        ( map Reconciliation.justificationTarget . Reconciliation.reconciliationJustifications
                <$> Reconciliation.findReconciliation i (bookReconciliation later)
            )
            `shouldBe` Just [Left observation]
    it "explains a ledger line addressed as JE-xxxxxxxx/n" $ do
        (ss, s, i) <- started
        c <-
            expectCommitted
                ( justifyDifference
                    (envOn 7)
                    s
                    (JustifyDifferenceRequest (refOf s i) (ssPaymentLine ss) ExternalError "銀行側の未反映")
                )
        let
            later = committedState c
        line <- expectResolved (resolveLine (bookLedger later) (ssPaymentLine ss))
        ( map Reconciliation.justificationTarget . Reconciliation.reconciliationJustifications
                <$> Reconciliation.findReconciliation i (bookReconciliation later)
            )
            `shouldBe` Just [Right line]
    it "rejects explaining the same item twice through the domain" $ do
        (ss, s, i) <- started
        c <-
            expectCommitted
                ( justifyDifference
                    (envOn 7)
                    s
                    (JustifyDifferenceRequest (refOf s i) (ssInterestObservation ss) TimingDifference "利息")
                )
        let
            later = committedState c
        justifyDifference
            (envOn 8)
            later
            (JustifyDifferenceRequest (refOf later i) (ssInterestObservation ss) TimingDifference "利息")
            `shouldSatisfy` isRejected
    it "rejects an item of another kind before reaching the domain" $ do
        (_, s, i) <- started
        requestErrors
            ( justifyDifference
                (envOn 7)
                s
                (JustifyDifferenceRequest (refOf s i) "EVT-00000000" OtherDifference "x")
            )
            `shouldBe` [WrongReferenceKind "EVT-00000000"]
