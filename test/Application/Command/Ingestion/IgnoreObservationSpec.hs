-- | 観測情報の対象外の指定（FR-IMP-011）。
module Application.Command.Ingestion.IgnoreObservationSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Ingestion.IgnoreObservation
import Application.Port.Ingestion.IgnoreObservation
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "ignoreObservation" $ do
    it "FR-IMP-011 ignores an observation with the reason" $ do
        (s, observations, refs) <- observationRefs
        observation <- firstOf observations
        ref <- firstOf refs
        c <- expectCommitted (ignoreObservation (envOn 4) s (IgnoreObservationRequest ref "口座間の振替"))
        ( Ingestion.observationResolution
                <$> Ingestion.findObservation observation (bookIngestion (committedState c))
            )
            `shouldSatisfy` \case Just (Ingestion.Ignored _) -> True; _ -> False
    it "rejects ignoring a resolved observation through the domain" $ do
        (s, observations, refs) <- observationRefs
        observation <- firstOf observations
        ref <- firstOf refs
        c <- expectCommitted (ignoreObservation (envOn 4) s (IgnoreObservationRequest ref "振替"))
        let
            later = committedState c
        ignoreObservation
            (envOn 5)
            later
            (IgnoreObservationRequest (displayObservationIn (bookIngestion later) observation) "振替")
            `shouldSatisfy` isRejected
