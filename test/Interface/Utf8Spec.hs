-- | ロケールが POSIX でも日本語出力で落ちないよう、UTF-8 を強制する。
module Interface.Utf8Spec (spec) where

import System.IO (char8, hGetEncoding, hSetEncoding, stderr, stdout, utf8)
import Test.Hspec

import Interface.Utf8 (forceUtf8)


spec :: Spec
spec = describe "forceUtf8（POSIXロケールでも日本語出力で落ちない）" $
    it "sets stdout and stderr to UTF-8 even after a non-UTF-8 encoding" $ do
        hSetEncoding stdout char8
        hSetEncoding stderr char8
        forceUtf8
        out <- hGetEncoding stdout
        err <- hGetEncoding stderr
        (show out, show err) `shouldBe` (show (Just utf8), show (Just utf8))
