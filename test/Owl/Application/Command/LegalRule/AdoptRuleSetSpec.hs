{- | 法令の規則の組の採用（FR-RUL-001, FR-RUL-004, FR-RUL-005）。

規則は検証のための架空のデータであり、実在の法令の値ではない。
-}
module Owl.Application.Command.LegalRule.AdoptRuleSetSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.LegalRule.AdoptRuleSet
import Owl.Application.Port.LegalRule.AdoptRuleSet
import Owl.Domain.Book
import Owl.Domain.LegalRule
import Support.AppFixtures


adopted :: IO (Committed AdoptRuleSetResponse)
adopted = do
    s <- bookCreated
    expectCommitted (adoptRuleSet (envOn 2) s (AdoptRuleSetRequest (ruleSet "test-2027.1" 1 0.2)))


spec :: Spec
spec = describe "adoptRuleSet" $ do
    it "FR-RUL-005 records a copy of the rule set in the book and answers with its version" $ do
        c <- adopted
        committedResponse c `shouldBe` AdoptRuleSetResponse "test-2027.1" 1
        findRuleSet (ruleSetVersion (ruleSet "test-2027.1" 1 0.2)) (bookLegalRules (committedState c))
            `shouldBe` Just (ruleSet "test-2027.1" 1 0.2)
    it "rejects adopting the same set again through the domain" $ do
        c <- adopted
        adoptRuleSet (envOn 3) (committedState c) (AdoptRuleSetRequest (ruleSet "test-2027.1" 1 0.2))
            `shouldSatisfy` isRejected
    it "FR-RUL-004 rejects a later set that rewrites an adopted rule version" $ do
        c <- adopted
        adoptRuleSet (envOn 3) (committedState c) (AdoptRuleSetRequest (ruleSet "test-2027.2" 1 0.25))
            `shouldSatisfy` isRejected
    it "accepts a later set with a new version of the rule" $ do
        c <- adopted
        later <-
            expectCommitted
                (adoptRuleSet (envOn 3) (committedState c) (AdoptRuleSetRequest (ruleSet "test-2027.2" 2 0.25)))
        map ruleSetVersion (adoptedRuleSets (bookLegalRules (committedState later)))
            `shouldBe` map ruleSetVersion [ruleSet "test-2027.1" 1 0.2, ruleSet "test-2027.2" 2 0.25]
