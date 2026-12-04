-- | プレゼンター：帳簿の作成の応答（UC-001, UX-006）。
module Owl.Interface.Presenter.Book.CreateBookSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Book.CreateBook (CreateBookResponse (..))
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.Book.CreateBook
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.AppFixtures (mentions)


spec :: Spec
spec = describe "presentCreatedBook" $
    it "UX-006 names the created book by its short id" $ do
        let
            notice = presentCreatedBook English (CreateBookResponse "BK-1")
        noticeTone notice `shouldBe` Succeeded
        notice `shouldSatisfy` mentions "BK-1"
