-- | 経済的事実の間の関係の記録（FR-EVT-005）。
module Application.Command.Fact.LinkFactsSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Application.Command.Env
import Application.Command.Fact.LinkFacts
import Application.Port.Fact.LinkFacts
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Fact (FactRelationKind (..), InitialFactStatus (..))
import Domain.Shared.Money (Currency (..), Money (..))
import Support.AppFixtures

import Domain.Fact qualified as Fact


-- | 二つの確定済みの事実と、最終状態での参照。
twoFacts :: IO (BookState, Text, Text)
twoFacts = do
    (s1, a) <- recordedFact 2 AsConfirmed =<< bookCreated
    (s2, b) <- recordedFact 3 AsConfirmed s1
    pure (s2, displayFactIn (bookFacts s2) a, displayFactIn (bookFacts s2) b)


spec :: Spec
spec = describe "linkFacts" $ do
    it "FR-EVT-005 records a settlement relation with its amount" $ do
        (s, a, b) <- twoFacts
        c <- expectCommitted (linkFacts (envOn 4) s (LinkFactsRequest b a Settles (Just 60000)))
        let
            facts = bookFacts (committedState c)
        i <- expectResolved (resolveFactLink facts (responseFactLink (committedResponse c)))
        (Fact.factLinkAmount <$> Fact.findFactLink i facts) `shouldBe` Just (Just (Money JPY 60000))
        (Fact.factLinkStatus <$> Fact.findFactLink i facts) `shouldBe` Just Fact.FactLinkActive
    it "rejects a self-link through the domain" $ do
        (s, a, _) <- twoFacts
        linkFacts (envOn 4) s (LinkFactsRequest a a RelatedTo Nothing) `shouldSatisfy` isRejected
    it "reports an unknown endpoint and a non-positive amount at once" $ do
        (s, a, _) <- twoFacts
        requestErrors (linkFacts (envOn 4) s (LinkFactsRequest a "EVT-00000000" Settles (Just 0)))
            `shouldBe` [UnknownReference "EVT-00000000", NonPositiveAmount 0]
