-- | 観測情報の照合候補の却下（FR-IMP-010）。
module Owl.Application.Command.Ingestion.RejectCandidateSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Ingestion.RejectCandidate
import Owl.Application.Port.Ingestion.RejectCandidate
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "rejectCandidate" $ do
    it "FR-IMP-010 rejects a candidate once and refuses to reject it again" $ do
        (s, observations, fact) <- withFact
        ref <- firstOf observations
        c <- expectCommitted (rejectCandidate (envOn 5) s (RejectCandidateRequest ref fact "別の取引"))
        let
            later = committedState c
        observation <- expectResolved (resolveObservation (bookIngestion later) ref)
        (Ingestion.observationResolution <$> Ingestion.findObservation observation (bookIngestion later))
            `shouldBe` Just Ingestion.Unresolved
        rejectCandidate
            (envOn 6)
            later
            (RejectCandidateRequest (displayObservationIn (bookIngestion later) observation) fact "別の取引")
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, observations, fact) <- withFact
        ref <- firstOf observations
        requestErrors (rejectCandidate (envOn 5) s (RejectCandidateRequest ref fact ""))
            `shouldBe` [EmptyReason "reason"]
