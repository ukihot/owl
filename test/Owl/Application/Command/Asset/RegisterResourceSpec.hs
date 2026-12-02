-- | 経済的資源の登録（FR-AST-001）。
module Owl.Application.Command.Asset.RegisterResourceSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Asset.RegisterResource
import Owl.Application.Port.Asset.RegisterResource
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Asset qualified as Asset


spec :: Spec
spec = describe "registerResource" $ do
    it "FR-AST-001 registers a resource with its acquisition fact" $ do
        (s, resource, fact, _) <- registered
        let
            input = Asset.resourceInput <$> Asset.findResource resource (bookAssets s)
        (Asset.resourceName <$> input) `shouldBe` Just "撮影機材"
        (Asset.acquisitionFacts <$> input) `shouldBe` Just [fact]
    it "rejects an unknown fact before reaching the domain" $ do
        s <- bookCreated
        requestErrors (registerResource (envOn 2) s (resourceRequest "EVT-00000000"))
            `shouldBe` [UnknownReference "EVT-00000000"]
    it "rejects an empty name through the domain" $ do
        s <- bookCreated
        registerResource (envOn 2) s (resourceRequest "EVT-00000000") {rgName = " ", rgFacts = []}
            `shouldSatisfy` isRejected
