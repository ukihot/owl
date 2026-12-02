-- | 証憑の関連付け（FR-EVD-004）。
module Owl.Application.Command.Evidence.LinkEvidenceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Evidence.LinkEvidence
import Owl.Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Owl.Application.Port.Evidence.LinkEvidence
import Owl.Application.Port.Evidence.RegisterEvidence (RegisterEvidenceResponse (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveEvidenceLink, resolveFact)
import Owl.Domain.Book
import Owl.Domain.Evidence
    ( SubjectEvidenceStatus (..)
    , deriveSubjectEvidenceStatus
    , findLink
    , linkNote
    )
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures


spec :: Spec
spec = describe "linkEvidence" $ do
    it "FR-EVD-004 keeps the note on the link and responds with a resolvable link" $ do
        sc <- scenario
        e <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
        l <-
            expectCommitted
                ( linkEvidence
                    (envOn 5)
                    (committedState e)
                    (LinkEvidenceRequest (scPurchaseFact sc) (responseEvidence (committedResponse e)) (Just "2 ページ目"))
                )
        let
            evidence = bookEvidence (committedState l)
        i <- expectResolved (resolveEvidenceLink evidence (responseLink (committedResponse l)))
        (linkNote =<< findLink i evidence) `shouldBe` Just "2 ページ目"
    it "links evidence to a fact addressed by its short id" $ do
        sc <- scenario
        e <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
        l <-
            expectCommitted
                ( linkEvidence
                    (envOn 5)
                    (committedState e)
                    (LinkEvidenceRequest (scPurchaseFact sc) (responseEvidence (committedResponse e)) Nothing)
                )
        fact <- expectResolved (resolveFact (bookFacts (committedState l)) (scPurchaseFact sc))
        deriveSubjectEvidenceStatus (RefFact fact) (bookEvidence (committedState l)) `shouldSatisfy` \case Evidenced [_] -> True; _ -> False
    it "links evidence to a journal line" $ do
        sc <- scenario
        e <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
        either (expectationFailure . show) (const (pure ())) $
            linkEvidence
                (envOn 5)
                (committedState e)
                (LinkEvidenceRequest (scPurchase sc <> "/1") (responseEvidence (committedResponse e)) Nothing)
    it "rejects a subject of an unsupported kind" $ do
        sc <- scenario
        e <- expectCommitted (registerEvidence (envOn 4) (scState sc) (evidenceRequest 'a'))
        requestErrors
            ( linkEvidence
                (envOn 5)
                (committedState e)
                (LinkEvidenceRequest "XYZ-00000000" (responseEvidence (committedResponse e)) Nothing)
            )
            `shouldBe` [WrongReferenceKind "XYZ-00000000"]
