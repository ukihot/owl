-- | 経済的資源の使用開始（FR-AST-002）。
module Owl.Application.Command.Asset.MarkAvailableSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Asset.MarkAvailable
import Owl.Application.Command.Asset.RegisterResource (registerResource)
import Owl.Application.Command.Env
import Owl.Application.Port.Asset.MarkAvailable
import Owl.Application.Port.Asset.RegisterResource
    ( RegisterResourceRequest (..)
    , RegisterResourceResponse (..)
    )
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Asset qualified as Asset


-- | 使用開始日を決めずに登録した資源。
notYetAvailable :: IO (BookState, Asset.ResourceId)
notYetAvailable = do
    s <- bookCreated
    r <-
        expectCommitted
            ( registerResource
                (envOn 2)
                s
                (resourceRequest "EVT-00000000") {rgAvailableOn = Nothing, rgFacts = []}
            )
    i <-
        expectResolved
            (resolveResource (bookAssets (committedState r)) (responseResource (committedResponse r)))
    pure (committedState r, i)


spec :: Spec
spec = describe "markAvailable" $ do
    it "FR-AST-002 records the date from which the resource is available" $ do
        (s, i) <- notYetAvailable
        c <-
            expectCommitted
                ( markAvailable
                    (envOn 3)
                    s
                    (MarkAvailableRequest (displayResourceIn (bookAssets s) i) (read "2027-03-01") "設置完了")
                )
        (Asset.availableOn . Asset.resourceInput <$> Asset.findResource i (bookAssets (committedState c)))
            `shouldBe` Just (Just (read "2027-03-01"))
    it "rejects a resource that is already available through the domain" $ do
        (s, i, _, _) <- registered
        markAvailable
            (envOn 5)
            s
            (MarkAvailableRequest (displayResourceIn (bookAssets s) i) (read "2027-03-01") "設置")
            `shouldSatisfy` isRejected
    it "reports an unknown resource and an empty reason at once" $ do
        s <- bookCreated
        requestErrors
            (markAvailable (envOn 2) s (MarkAvailableRequest "AST-00000000" (read "2027-03-01") ""))
            `shouldBe` [UnknownReference "AST-00000000", EmptyReason "reason"]
