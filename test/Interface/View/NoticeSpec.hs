-- | 知らせの折り返し：空白のない長い行でも右端で切れない。
module Interface.View.NoticeSpec (spec) where

import Brick.Widgets.Core (textWidth)
import Test.Hspec
import Test.QuickCheck (checkCoverage, chooseInt, cover, elements, forAll, listOf)

import Data.Text qualified as T

import Interface.View.Notice (wrapLine)


spec :: Spec
spec = describe "wrapLine（検証エラーの選択肢一覧を右端で切らない）" $ do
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
    it "does not split when the width is 1 or less, and keeps an empty line" $ do
        wrapLine 1 "あいう" `shouldBe` ["あいう"]
        wrapLine 0 "abc" `shouldBe` ["abc"]
        wrapLine (-3) "abc" `shouldBe` ["abc"]
        wrapLine 10 "" `shouldBe` [""]
    it "puts a full-width character wider than the width on its own line" $
        wrapLine 2 "aあb" `shouldBe` ["a", "あ", "b"]
    it "preserves the text and respects the width for mixed input" $
        checkCoverage $
            forAll (chooseInt (2, 30)) $ \width ->
                forAll (listOf (elements "abあいう、：")) $ \chars ->
                    let
                        line = T.pack chars
                        wrapped = wrapLine width line
                    in
                        cover 20 (textWidth line > width) "wraps"
                            $ cover 5 (textWidth line <= width) "fits"
                            $ T.concat wrapped == line
                                && all (\chunk -> textWidth chunk <= width) wrapped
                                && not (null wrapped)
