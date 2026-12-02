-- | 固定資産の評価の開始（FR-AST-003, FR-AST-004）。
module Owl.Application.Command.Asset.EstablishValuationSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Asset.EstablishValuation
import Owl.Application.Command.Env
import Owl.Application.Port.Asset.EstablishValuation
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Asset qualified as Asset
import Owl.Domain.Decision qualified as Decision


spec :: Spec
spec = describe "establishValuation" $ do
    it
        "FR-AST-003 FR-AST-004 establishes the valuation and records the estimate as a confirmed decision"
        $ do
            (s, resource, _, decision) <- registered
            c <-
                expectCommitted
                    ( establishValuation
                        (envOn 5)
                        s
                        (valuationRequest (displayResourceIn (bookAssets s) resource) decision)
                    )
            let
                later = committedState c
            estimate <-
                expectResolved
                    (resolveDecision (bookDecisions later) (responseEstimateDecision (committedResponse c)))
            (Asset.findValuation resource (bookAssets later)) `shouldSatisfy` (/= Nothing)
            (Decision.decisionStatus <$> Decision.findDecision estimate (bookDecisions later))
                `shouldBe` Just Decision.Confirmed
    it "rejects a cost that differs from the recognized amount through the domain" $ do
        (s, resource, _, decision) <- registered
        establishValuation
            (envOn 5)
            s
            (valuationRequest (displayResourceIn (bookAssets s) resource) decision) {evCost = 99999}
            `shouldSatisfy` isRejected
    it "reports an unknown account and an empty reason at once" $ do
        (s, resource, _, decision) <- registered
        requestErrors
            ( establishValuation
                (envOn 5)
                s
                (valuationRequest (displayResourceIn (bookAssets s) resource) decision)
                    { evExpenseAccount = "9999"
                    , evReason = ""
                    }
            )
            `shouldBe` [UnknownAccountCode "9999", EmptyReason "reason"]
