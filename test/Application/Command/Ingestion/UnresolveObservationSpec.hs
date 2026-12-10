-- | 観測情報の判定の取消（FR-IMP-012）。
module Application.Command.Ingestion.UnresolveObservationSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Application.Command.Ingestion.UnresolveObservation
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Application.Port.Ingestion.UnresolveObservation
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "unresolveObservation" $ do
    it "FR-IMP-012 returns a resolved observation to unresolved" $ do
        (s, observations, refs) <- observationRefs
        observation <- firstOf observations
        ref <- firstOf refs
        i <- expectCommitted (ignoreObservation (envOn 4) s (IgnoreObservationRequest ref "振替"))
        let
            ignored = committedState i
        c <-
            expectCommitted
                ( unresolveObservation
                    (envOn 5)
                    ignored
                    (UnresolveObservationRequest (displayObservationIn (bookIngestion ignored) observation) "誤って対象外にした")
                )
        ( Ingestion.observationResolution
                <$> Ingestion.findObservation observation (bookIngestion (committedState c))
            )
            `shouldBe` Just Ingestion.Unresolved
    it "rejects an unresolved observation through the domain" $ do
        (s, _, refs) <- observationRefs
        ref <- firstOf refs
        unresolveObservation (envOn 4) s (UnresolveObservationRequest ref "取消") `shouldSatisfy` isRejected
