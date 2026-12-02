module Owl.Domain.Shared.ValidationSpec (spec) where

import Test.Hspec

import Owl.Domain.Shared.Validation


spec :: Spec
spec = describe "3.5 Validation accumulates every failure" $ do
    it "succeeds when all succeed" $
        toEither ((,) <$> ok 1 <*> ok 'a') `shouldBe` (Right (1 :: Int, 'a') :: Either [String] (Int, Char))
    it "collects all failures instead of stopping at the first" $
        toEither ((,,) <$> failure ["a"] <*> ok 'x' <*> failure ["b"])
            `shouldBe` (Left ["a", "b"] :: Either [String] ((), Char, ()))
    it "check turns a false condition into a failure" $ do
        toEither (check False "bad") `shouldBe` (Left ["bad"] :: Either [String] ())
        toEither (check True "bad") `shouldBe` (Right () :: Either [String] ())
