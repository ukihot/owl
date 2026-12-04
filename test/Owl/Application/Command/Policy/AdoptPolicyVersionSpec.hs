-- | 会計方針の新しい版の採用（FR-POL-003〜005, PO1〜PO4）。
module Owl.Application.Command.Policy.AdoptPolicyVersionSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Policy.AdoptPolicyVersion
import Owl.Application.Port.Policy.AdoptPolicyVersion
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Owl.Domain.Policy
    ( applicablePolicy
    , policyRounding
    , policyTransition
    , versionContent
    )
import Owl.Domain.Shared.Money (RoundingMethod (..))
import Support.AppFixtures


request :: AdoptPolicyVersionRequest
request = AdoptPolicyVersionRequest Prospective (read "2027-07-01") (Just HalfUp) Nothing "端数処理を四捨五入に変更"


spec :: Spec
spec = describe "adoptPolicyVersion" $ do
    it "adopts a new version from its effective date and keeps the earlier version for earlier dates" $ do
        s <- bookCreated
        c <- expectCommitted (adoptPolicyVersion (envOn 2) s request)
        let
            policies = bookPolicies (committedState c)
        responsePolicyVersion (committedResponse c) `shouldBe` "owl-jp-ifrs-oriented@2"
        (policyRounding . versionContent <$> applicablePolicy (read "2027-08-01") policies)
            `shouldBe` Just HalfUp
        (policyRounding . versionContent <$> applicablePolicy (read "2027-06-30") policies)
            `shouldBe` Just Down
    it "PO2 FR-CHG-001 records retrospective application on its own policy version" $ do
        s <- bookCreated
        c <- expectCommitted (adoptPolicyVersion (envOn 2) s request {apTransition = Retrospective})
        let
            policies = bookPolicies (committedState c)
            transitionOn date = policyTransition . versionContent <$> applicablePolicy date policies
        transitionOn (read "2027-07-01") `shouldBe` Just Retrospective
        transitionOn (read "2027-06-30") `shouldBe` Just Prospective
    it "rejects a non-positive capitalization threshold before reaching the domain" $ do
        s <- bookCreated
        requestErrors (adoptPolicyVersion (envOn 2) s request {apCapitalizationThreshold = Just 0})
            `shouldBe` [NonPositiveAmount 0]
    it "rejects an empty reason before reaching the domain" $ do
        s <- bookCreated
        requestErrors (adoptPolicyVersion (envOn 2) s request {apReason = ""})
            `shouldBe` [EmptyReason "reason"]
    it "rejects a version that does not start after the current one through the domain (PO1)" $ do
        s <- bookCreated
        adoptPolicyVersion (envOn 2) s request {apEffectiveFrom = read "2026-12-01"}
            `shouldSatisfy` isRejected
