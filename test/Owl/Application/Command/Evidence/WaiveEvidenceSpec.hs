-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）。
module Owl.Application.Command.Evidence.WaiveEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.WaiveEvidence
import Owl.Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Owl.Application.Port.Evidence.WaiveEvidence
import Owl.Application.Port.LegalRule.AdoptRuleSet (AdoptRuleSetRequest (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveFact)
import Owl.Domain.Book
import Owl.Domain.Evidence
    ( SubjectEvidenceStatus (..)
    , WaiverKind (..)
    , deriveSubjectEvidenceStatus
    )
import Owl.Domain.LegalRule (ruleRef, ruleSetRules)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures


spec :: Spec
spec = describe "waiveEvidence" $ do
    it "waives evidence for a fact with a reason, distinguishing 'unobtainable' (FR-TRC-025)" $ do
        sc <- scenario
        w <-
            expectCommitted
                ( waiveEvidence
                    (envOn 4)
                    (scState sc)
                    (WaiveEvidenceRequest (scPurchaseFact sc) Unobtainable "紛失・再発行不可")
                )
        fact <- expectResolved (resolveFact (bookFacts (committedState w)) (scPurchaseFact sc))
        deriveSubjectEvidenceStatus (RefFact fact) (bookEvidence (committedState w)) `shouldSatisfy` \case Waived Unobtainable _ -> True; _ -> False
    it "rejects a waiver without a reason" $ do
        sc <- scenario
        requestErrors
            (waiveEvidence (envOn 4) (scState sc) (WaiveEvidenceRequest (scPurchaseFact sc) NotRequired ""))
            `shouldBe` [EmptyReason "reason"]
    it "FR-EVD-007 FR-RUL-005 waives evidence by a legal exception the book has adopted" $ do
        sc <- scenario
        adopted <-
            expectCommitted
                (adoptRuleSet (envOn 4) (scState sc) (AdoptRuleSetRequest (ruleSet "test-2027.1" 1 0.2)))
        let
            exception = LegalExceptionApplied (ruleRef (adoptedRule (ruleSet "test-2027.1" 1 0.2)))
        w <-
            expectCommitted
                ( waiveEvidence
                    (envOn 5)
                    (committedState adopted)
                    (WaiveEvidenceRequest (scPurchaseFact sc) exception "法令上の例外を適用")
                )
        fact <- expectResolved (resolveFact (bookFacts (committedState w)) (scPurchaseFact sc))
        deriveSubjectEvidenceStatus (RefFact fact) (bookEvidence (committedState w))
            `shouldSatisfy` \case Waived kind _ -> kind == exception; _ -> False
    it "FR-RUL-005 rejects a legal exception before the book adopts its rule" $ do
        sc <- scenario
        waiveEvidence
            (envOn 4)
            (scState sc)
            ( WaiveEvidenceRequest
                (scPurchaseFact sc)
                (LegalExceptionApplied (ruleRef (adoptedRule (ruleSet "test-2027.1" 1 0.2))))
                "法令上の例外を適用"
            )
            `shouldSatisfy` isRejected
    where
        adoptedRule set = case ruleSetRules set of
            r : _ -> r
            [] -> error "fixture rule set is empty"
