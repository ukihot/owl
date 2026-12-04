-- | 観測情報に基づく経済的事実の記録（FR-EVT-001, FR-IMP-009）。
module Owl.Application.Command.Fact.RecordObservedFactSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.RecordObservedFact
import Owl.Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Owl.Application.Port.Fact.RecordObservedFact
import Owl.Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ingestion qualified as Ingestion


observedPayment :: FactContentRequest
observedPayment = purchaseContent {fcKind = Fact.Payment, fcDescription = "機材の代金の支払", fcAmount = 60000}


spec :: Spec
spec = describe "recordObservedFact" $ do
    it
        "FR-EVT-001 FR-IMP-009 records a confirmed fact observed in the statement and identifies the observation with it"
        $ do
            (s, observations) <- imported
            observation <- firstOf observations
            let
                ref = displayObservationIn (bookIngestion s) observation
            c <-
                expectCommitted
                    ( recordObservedFact
                        (envOn 4)
                        s
                        (RecordObservedFactRequest Nothing (ref :| []) observedPayment "明細の支払")
                    )
            let
                later = committedState c
            fact <- expectResolved (resolveFact (bookFacts later) (responseObservedFact (committedResponse c)))
            (Fact.factOrigin <$> Fact.findFact fact (bookFacts later))
                `shouldBe` Just (Fact.Observed (observation :| []))
            (Fact.factStatus <$> Fact.findFact fact (bookFacts later)) `shouldBe` Just Fact.Confirmed
            (Ingestion.observationResolution <$> Ingestion.findObservation observation (bookIngestion later))
                `shouldSatisfy` \case Just (Ingestion.Identified f _ _) -> f == fact; _ -> False
    it "records nothing when an observation is already resolved (one transaction)" $ do
        (s, observations) <- imported
        observation <- firstOf observations
        i <-
            expectCommitted
                ( ignoreObservation
                    (envOn 4)
                    s
                    (IgnoreObservationRequest (displayObservationIn (bookIngestion s) observation) "振替")
                )
        let
            ignored = committedState i
        recordObservedFact
            (envOn 5)
            ignored
            ( RecordObservedFactRequest
                Nothing
                (displayObservationIn (bookIngestion ignored) observation :| [])
                observedPayment
                "明細の支払"
            )
            `shouldSatisfy` isRejected
    it "reports an unknown observation and an empty reason at once" $ do
        s <- bookCreated
        requestErrors
            ( recordObservedFact
                (envOn 2)
                s
                (RecordObservedFactRequest Nothing ("OBS-00000000" :| []) observedPayment "")
            )
            `shouldBe` [UnknownReference "OBS-00000000", EmptyReason "reason"]
