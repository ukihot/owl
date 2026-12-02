-- | 耐用年数・残存価額の見積りの変更（FR-AST-006）。
module Owl.Application.Command.Asset.ReviseEstimateSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Asset.ReviseEstimate
import Owl.Application.Command.Env
import Owl.Application.Port.Asset.ReviseEstimate
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (EstimateRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Asset qualified as Asset


spec :: Spec
spec = describe "reviseEstimate" $ do
    it "FR-AST-006 adds an estimate version from the effective date and keeps the earlier one" $ do
        a <- valued
        let
            s = asState a
        c <-
            expectCommitted
                ( reviseEstimate
                    (envOn 6)
                    s
                    ( ReviseEstimateRequest
                        (displayResourceIn (bookAssets s) (asResource a))
                        (read "2027-04-01")
                        (EstimateRequest 36 0)
                        "使用頻度の増加"
                    )
                )
        ( length . Asset.valuationEstimates
                <$> Asset.findValuation (asResource a) (bookAssets (committedState c))
            )
            `shouldBe` Just 2
        _ <-
            expectResolved
                (resolveDecision (bookDecisions (committedState c)) (responseRevisionDecision (committedResponse c)))
        pure ()
    it "rejects a non-positive useful life through the domain" $ do
        a <- valued
        let
            s = asState a
        reviseEstimate
            (envOn 6)
            s
            ( ReviseEstimateRequest
                (displayResourceIn (bookAssets s) (asResource a))
                (read "2027-04-01")
                (EstimateRequest 0 0)
                "変更"
            )
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        a <- valued
        let
            s = asState a
        requestErrors
            ( reviseEstimate
                (envOn 6)
                s
                ( ReviseEstimateRequest
                    (displayResourceIn (bookAssets s) (asResource a))
                    (read "2027-04-01")
                    (EstimateRequest 36 0)
                    ""
                )
            )
            `shouldBe` [EmptyReason "reason"]
