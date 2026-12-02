-- | 証憑の差替え（FR-EVD-005）。
module Owl.Application.Command.Evidence.SupersedeEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Owl.Application.Command.Evidence.SupersedeEvidence
import Owl.Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Owl.Application.Port.Evidence.SupersedeEvidence
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Evidence (EvidenceId)
import Support.AppFixtures

import Owl.Domain.Evidence qualified as Evidence


-- | 内容の異なる 2 つの証憑を登録した帳簿と、その正式な ID。
twoEvidence :: IO (BookState, EvidenceId, EvidenceId)
twoEvidence = do
    s <- bookCreated
    a <- expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'a'))
    b <- expectCommitted (registerEvidence (envOn 3) (committedState a) (evidenceRequest 'b'))
    i <-
        expectResolved
            (resolveEvidence (bookEvidence (committedState a)) (responseEvidence (committedResponse a)))
    j <-
        expectResolved
            (resolveEvidence (bookEvidence (committedState b)) (responseEvidence (committedResponse b)))
    pure (committedState b, i, j)


spec :: Spec
spec = describe "supersedeEvidence" $ do
    it "FR-EVD-005 marks the old evidence as superseded by the new one with the reason" $ do
        (s, old, new) <- twoEvidence
        let
            ev = bookEvidence s
        c <-
            expectCommitted
                ( supersedeEvidence
                    (envOn 4)
                    s
                    (SupersedeEvidenceRequest (displayEvidenceIn ev old) (displayEvidenceIn ev new) "鮮明な画像に差替え")
                )
        (Evidence.evidenceStatus <$> Evidence.findEvidence old (bookEvidence (committedState c)))
            `shouldSatisfy` \case Just (Evidence.Superseded by _) -> by == new; _ -> False
    it "rejects superseding with the same evidence through the domain" $ do
        (s, old, _) <- twoEvidence
        let
            ref = displayEvidenceIn (bookEvidence s) old
        supersedeEvidence (envOn 4) s (SupersedeEvidenceRequest ref ref "差替え") `shouldSatisfy` isRejected
    it "reports an unknown new evidence and an empty reason at once" $ do
        (s, old, _) <- twoEvidence
        requestErrors
            ( supersedeEvidence
                (envOn 4)
                s
                (SupersedeEvidenceRequest (displayEvidenceIn (bookEvidence s) old) "EVD-00000000" "")
            )
            `shouldBe` [UnknownReference "EVD-00000000", EmptyReason "reason"]
