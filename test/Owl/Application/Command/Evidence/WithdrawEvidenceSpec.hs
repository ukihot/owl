-- | 証憑の取下げ（FR-EVD-006）。
module Owl.Application.Command.Evidence.WithdrawEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Owl.Application.Command.Evidence.WithdrawEvidence
import Owl.Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Owl.Application.Port.Evidence.WithdrawEvidence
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
spec = describe "withdrawEvidence" $ do
    it "FR-EVD-006 withdraws evidence with the reason and keeps it" $ do
        (s, i, _) <- twoEvidence
        c <-
            expectCommitted
                ( withdrawEvidence
                    (envOn 4)
                    s
                    (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence s) i) "別の取引の証憑")
                )
        (Evidence.evidenceStatus <$> Evidence.findEvidence i (bookEvidence (committedState c)))
            `shouldSatisfy` \case Just (Evidence.Withdrawn _) -> True; _ -> False
    it "rejects withdrawing twice through the domain" $ do
        (s, i, _) <- twoEvidence
        c <-
            expectCommitted
                (withdrawEvidence (envOn 4) s (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence s) i) "誤り"))
        let
            later = committedState c
        withdrawEvidence
            (envOn 5)
            later
            (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence later) i) "誤り")
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, i, _) <- twoEvidence
        requestErrors
            (withdrawEvidence (envOn 4) s (WithdrawEvidenceRequest (displayEvidenceIn (bookEvidence s) i) " "))
            `shouldBe` [EmptyReason "reason"]
