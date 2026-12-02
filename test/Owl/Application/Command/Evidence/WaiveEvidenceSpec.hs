-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）。
module Owl.Application.Command.Evidence.WaiveEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.WaiveEvidence
import Owl.Application.Port.Evidence.WaiveEvidence
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveFact)
import Owl.Domain.Book
import Owl.Domain.Evidence
    ( SubjectEvidenceStatus (..)
    , WaiverKind (..)
    , deriveSubjectEvidenceStatus
    )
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
