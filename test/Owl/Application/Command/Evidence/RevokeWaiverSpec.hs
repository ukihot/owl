-- | 証憑不要・取得不能の宣言の撤回（FR-EVD-007）。
module Owl.Application.Command.Evidence.RevokeWaiverSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.RevokeWaiver
import Owl.Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Owl.Application.Port.Evidence.RevokeWaiver
import Owl.Application.Port.Evidence.WaiveEvidence
    ( WaiveEvidenceRequest (..)
    , WaiveEvidenceResponse (..)
    )
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Evidence (LinkId, WaiverKind (..))
import Support.AppFixtures

import Owl.Domain.Evidence qualified as Evidence


waived :: IO (BookState, LinkId)
waived = do
    sc <- scenario
    w <-
        expectCommitted
            ( waiveEvidence
                (envOn 4)
                (scState sc)
                (WaiveEvidenceRequest (scPurchaseFact sc) Unobtainable "請求書を紛失")
            )
    i <-
        expectResolved
            (resolveWaiver (bookEvidence (committedState w)) (responseWaiver (committedResponse w)))
    pure (committedState w, i)


spec :: Spec
spec = describe "revokeWaiver" $ do
    it "FR-EVD-007 revokes a waiver with the reason and keeps it" $ do
        (s, i) <- waived
        c <-
            expectCommitted
                (revokeWaiver (envOn 5) s (RevokeWaiverRequest (displayWaiverIn (bookEvidence s) i) "再発行された"))
        (Evidence.waiverStatus <$> Evidence.findWaiver i (bookEvidence (committedState c)))
            `shouldSatisfy` \case Just (Evidence.Revoked _) -> True; _ -> False
    it "rejects revoking twice through the domain" $ do
        (s, i) <- waived
        c <-
            expectCommitted
                (revokeWaiver (envOn 5) s (RevokeWaiverRequest (displayWaiverIn (bookEvidence s) i) "誤り"))
        let
            later = committedState c
        revokeWaiver (envOn 6) later (RevokeWaiverRequest (displayWaiverIn (bookEvidence later) i) "誤り")
            `shouldSatisfy` isRejected
    it "reports an unknown waiver and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (revokeWaiver (envOn 2) s (RevokeWaiverRequest "LNK-00000000" ""))
            `shouldBe` [UnknownReference "LNK-00000000", EmptyReason "reason"]
