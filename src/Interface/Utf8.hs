{- | 文字コードの固定：ロケールが POSIX（@LC_ALL=C@ 等）でも日本語を出力できるよう、
起動時に標準入出力とロケールエンコーディングを UTF-8 にする。
-}
module Interface.Utf8
    ( forceUtf8
    )
where

import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import System.IO (hSetEncoding, stderr, stdin, stdout, utf8)


forceUtf8 :: IO ()
forceUtf8 = do
    setLocaleEncoding utf8
    setFileSystemEncoding utf8
    hSetEncoding stdin utf8
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
