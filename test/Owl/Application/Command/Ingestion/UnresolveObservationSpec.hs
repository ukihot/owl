-- | 観測情報の判定の取消（FR-IMP-012）。
module Owl.Application.Command.Ingestion.UnresolveObservationSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Owl.Application.Command.Ingestion.UnresolveObservation
import Owl.Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Owl.Application.Port.Ingestion.UnresolveObservation
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ingestion qualified as Ingestion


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
