module Owl.Domain.Shared.ReasonSpec (spec) where

import Owl.Domain.Shared.Reason
import Test.Hspec

spec :: Spec
spec = describe "5.4 mkReason" $ do
  it "accepts non-empty text" $ fmap reasonText (mkReason "誤った分類") `shouldBe` Right "誤った分類"
  it "trims surrounding whitespace" $ fmap reasonText (mkReason "  typo \n") `shouldBe` Right "typo"
  it "rejects empty text" $ mkReason "" `shouldBe` Left EmptyReason
  it "rejects whitespace-only text" $ mkReason " \t\n　" `shouldBe` Left EmptyReason
