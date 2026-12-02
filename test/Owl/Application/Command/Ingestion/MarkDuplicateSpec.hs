-- | 観測情報の重複の確認（FR-IMP-005）。
module Owl.Application.Command.Ingestion.MarkDuplicateSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Ingestion.MarkDuplicate
import Owl.Application.Port.Ingestion.MarkDuplicate
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ingestion qualified as Ingestion


spec :: Spec
spec = describe "markDuplicate" $ do
    it "FR-IMP-005 marks an observation as a user-confirmed duplicate of another" $ do
        (s, observations, refs) <- observationRefs
        case (observations, refs) of
            ([original, copy], [originalRef, copyRef]) -> do
                c <-
                    expectCommitted (markDuplicate (envOn 4) s (MarkDuplicateRequest copyRef originalRef "同じ取引の二重出力"))
                ( Ingestion.observationResolution
                        <$> Ingestion.findObservation copy (bookIngestion (committedState c))
                    )
                    `shouldSatisfy` \case Just (Ingestion.Duplicate o (Ingestion.UserConfirmedDuplicate _)) -> o == original; _ -> False
            _ -> expectationFailure "expected two observations"
    it "rejects marking an observation as a duplicate of itself through the domain" $ do
        (s, _, refs) <- observationRefs
        ref <- firstOf refs
        markDuplicate (envOn 4) s (MarkDuplicateRequest ref ref "誤り") `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, _, refs) <- observationRefs
        ref <- firstOf refs
        requestErrors (markDuplicate (envOn 4) s (MarkDuplicateRequest ref ref ""))
            `shouldBe` [EmptyReason "reason"]
