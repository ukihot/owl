-- | 証憑の関連付けの解除（FR-EVD-004）。
module Owl.Application.Command.Evidence.UnlinkEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.LinkEvidence (linkEvidence)
import Owl.Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Owl.Application.Command.Evidence.UnlinkEvidence
import Owl.Application.Port.Evidence.LinkEvidence
    ( LinkEvidenceRequest (..)
    , LinkEvidenceResponse (..)
    )
import Owl.Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Owl.Application.Port.Evidence.UnlinkEvidence
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Evidence (LinkId)
import Support.AppFixtures

import Owl.Domain.Evidence qualified as Evidence


-- | 購入の事実に証憑を関連付けた帳簿と、関連付けの正式な ID。
linked :: IO (BookState, LinkId)
linked = do
    sc <- scenario
    e <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
    l <-
        expectCommitted
            ( linkEvidence
                (envOn 5)
                (committedState e)
                (LinkEvidenceRequest (scPurchaseFact sc) (responseEvidence (committedResponse e)) Nothing)
            )
    i <-
        expectResolved
            (resolveEvidenceLink (bookEvidence (committedState l)) (responseLink (committedResponse l)))
    pure (committedState l, i)


spec :: Spec
spec = describe "unlinkEvidence" $ do
    it "FR-EVD-004 unlinks with the reason and keeps the link" $ do
        (s, i) <- linked
        c <-
            expectCommitted
                ( unlinkEvidence
                    (envOn 6)
                    s
                    (UnlinkEvidenceRequest (displayEvidenceLinkIn (bookEvidence s) i) "別の取引の証憑")
                )
        (Evidence.linkStatus <$> Evidence.findLink i (bookEvidence (committedState c)))
            `shouldSatisfy` \case Just (Evidence.Unlinked _) -> True; _ -> False
    it "rejects unlinking twice through the domain" $ do
        (s, i) <- linked
        c <-
            expectCommitted
                (unlinkEvidence (envOn 6) s (UnlinkEvidenceRequest (displayEvidenceLinkIn (bookEvidence s) i) "誤り"))
        let
            later = committedState c
        unlinkEvidence
            (envOn 7)
            later
            (UnlinkEvidenceRequest (displayEvidenceLinkIn (bookEvidence later) i) "誤り")
            `shouldSatisfy` isRejected
    it "reports an unknown link and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (unlinkEvidence (envOn 2) s (UnlinkEvidenceRequest "LNK-00000000" ""))
            `shouldBe` [UnknownReference "LNK-00000000", EmptyReason "reason"]
