module Main (main) where

import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec (hspec)

import Spec qualified


-- Windows のコンソール既定の文字コードに依存せず、日本語のテスト名を出力する。
main :: IO ()
main = do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hspec Spec.spec
