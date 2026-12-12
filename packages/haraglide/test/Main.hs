module Main (main) where

import System.IO (hSetEncoding, stdout, utf8)
import Test.Hspec (hspec)

import Haraglide.GeneratedSpec qualified
import Haraglide.JsonSpec qualified
import Haraglide.LocaleSpec qualified
import Haraglide.ModelSpec qualified


main :: IO ()
main = do
    hSetEncoding stdout utf8
    hspec do
        Haraglide.JsonSpec.spec
        Haraglide.LocaleSpec.spec
        Haraglide.ModelSpec.spec
        Haraglide.GeneratedSpec.spec
