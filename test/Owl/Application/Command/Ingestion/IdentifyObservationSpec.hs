-- | 観測情報と経済的事実の同一性の確認（FR-IMP-009）。
module Owl.Application.Command.Ingestion.IdentifyObservationSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Ingestion.IdentifyObservation
import Owl.Application.Port.Ingestion.IdentifyObservation
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "identifyObservation" $ do
    it "FR-IMP-009 records who identified the observation with which fact and why" $ do
        (s, observations, fact) <- withFact
        ref <- firstOf observations
        c <-
            expectCommitted (identifyObservation (envOn 5) s (IdentifyObservationRequest ref fact "金額と日付が一致"))
        let
            later = committedState c
        factId <- expectResolved (resolveFact (bookFacts later) fact)
        observation <- expectResolved (resolveObservation (bookIngestion later) ref)
        (Ingestion.observationResolution <$> Ingestion.findObservation observation (bookIngestion later))
            `shouldSatisfy` \case
                Just (Ingestion.Identified f actor _) -> f == factId && actor == envActor (envOn 5)
                _ -> False
    it "rejects a draft fact through the domain" $ do
        (s, observations) <- imported
        (later, fact) <- recordedFact 4 Fact.AsDraft s
        observation <- firstOf observations
        identifyObservation
            (envOn 5)
            later
            ( IdentifyObservationRequest
                (displayObservationIn (bookIngestion later) observation)
                (displayFactIn (bookFacts later) fact)
                "一致"
            )
            `shouldSatisfy` isRejected
    it "reports an unknown observation, an unknown fact and an empty reason at once" $ do
        s <- bookCreated
        requestErrors
            (identifyObservation (envOn 2) s (IdentifyObservationRequest "OBS-00000000" "EVT-00000000" ""))
            `shouldBe` [UnknownReference "OBS-00000000", UnknownReference "EVT-00000000", EmptyReason "reason"]
