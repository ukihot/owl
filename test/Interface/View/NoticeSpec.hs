-- | 知らせの折り返し：空白のない長い行でも右端で切れない。
module Interface.View.NoticeSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Interface.View.Notice (wrapLine)


spec :: Spec
spec = describe "wrapLine" $ do
    it "keeps a short line as it is" $
        wrapLine 80 "短い行" `shouldBe` ["短い行"]
    it "breaks a long line without spaces by display width" $ do
        let
            line = "会計処理：次のどれかを入力してください：expense、capitalize-ppe、recognize-payable"
            wrapped = wrapLine 40 line
        T.concat wrapped `shouldBe` line
        length wrapped `shouldSatisfy` (> 1)
    it "counts full-width characters as two columns" $
        wrapLine 4 "あいう" `shouldBe` ["あい", "う"]
