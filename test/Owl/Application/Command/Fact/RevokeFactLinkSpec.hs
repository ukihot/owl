-- | 経済的事実の間の関係の取消（FR-TRC-007）。
module Owl.Application.Command.Fact.RevokeFactLinkSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Fact.LinkFacts (linkFacts)
import Owl.Application.Command.Fact.RevokeFactLink
import Owl.Application.Port.Fact.LinkFacts (LinkFactsRequest (..), LinkFactsResponse (..))
import Owl.Application.Port.Fact.RevokeFactLink
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Fact (FactRelationKind (..), InitialFactStatus (..))
import Owl.Domain.Shared.Id (Id, Kind (..))
import Support.AppFixtures

import Owl.Domain.Fact qualified as Fact


linked :: IO (BookState, Id 'KLink)
linked = do
    (s1, a) <- recordedFact 2 AsConfirmed =<< bookCreated
    (s2, b) <- recordedFact 3 AsConfirmed s1
    c <-
        expectCommitted
            ( linkFacts
                (envOn 4)
                s2
                (LinkFactsRequest (displayFactIn (bookFacts s2) b) (displayFactIn (bookFacts s2) a) RelatedTo Nothing)
            )
    i <-
        expectResolved
            (resolveFactLink (bookFacts (committedState c)) (responseFactLink (committedResponse c)))
    pure (committedState c, i)


spec :: Spec
spec = describe "revokeFactLink" $ do
    it "FR-TRC-007 revokes a relation with the reason and keeps the relation" $ do
        (s, i) <- linked
        c <-
            expectCommitted
                (revokeFactLink (envOn 5) s (RevokeFactLinkRequest (displayFactLinkIn (bookFacts s) i) "関係の誤り"))
        (Fact.factLinkStatus <$> Fact.findFactLink i (bookFacts (committedState c)))
            `shouldSatisfy` \case Just (Fact.FactLinkRevokedStatus _) -> True; _ -> False
    it "rejects revoking twice through the domain" $ do
        (s, i) <- linked
        c <-
            expectCommitted
                (revokeFactLink (envOn 5) s (RevokeFactLinkRequest (displayFactLinkIn (bookFacts s) i) "誤り"))
        let
            later = committedState c
        revokeFactLink (envOn 6) later (RevokeFactLinkRequest (displayFactLinkIn (bookFacts later) i) "誤り")
            `shouldSatisfy` isRejected
    it "reports an unknown relation and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (revokeFactLink (envOn 2) s (RevokeFactLinkRequest "LNK-00000000" ""))
            `shouldBe` [UnknownReference "LNK-00000000", EmptyReason "reason"]
