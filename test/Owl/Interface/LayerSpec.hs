{- | プレゼンテーション層は hushway との連携（基盤層）を知らない（設計書 9.9.1）。

hushway の起動・監督・IPC は 'Owl.Infrastructure.Engine'・'Owl.Infrastructure.Ipc'、偽の通信は
'Owl.Infrastructure.NetworkDemo' が担い、起動の組み立て（@app/Main.hs@）が画面に渡す。
-}
module Owl.Interface.LayerSpec (spec) where

import Control.Monad (forM)
import Data.List (isPrefixOf)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Support.SourceFiles (haskellFiles)


-- | 画面が import してはならないモジュール（の接頭辞）。
engineModules :: [String]
engineModules =
    [ "Owl.Infrastructure.Engine"
    , "Owl.Infrastructure.Ipc"
    , "Owl.Infrastructure.NetworkDemo"
    , "Owl.Infrastructure.Device"
    ]


-- | import しているモジュールの名前。
importsOf :: String -> [String]
importsOf source =
    [ name
    | line <- lines source
    , ("import" : rest) <- [words line]
    , name : _ <- [dropWhile (`elem` ["qualified", "{-#", "SOURCE", "#-}"]) rest]
    ]


spec :: Spec
spec = describe "the presentation layer" $ do
    it "reads module names from import lines" $
        importsOf
            "import Data.Text (Text)\nimport qualified Owl.Infrastructure.Engine as E\n-- import Owl.Infrastructure.Ipc\n"
            `shouldBe` ["Data.Text", "Owl.Infrastructure.Engine"]
    it "does not import the hushway integration, which belongs to the infrastructure layer" $ do
        files <- haskellFiles "src/Owl/Interface"
        length files `shouldSatisfy` (> 10)
        found <- forM files \file -> do
            source <- T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file
            pure [(file, m) | m <- importsOf source, any (`isPrefixOf` m) engineModules]
        concat found `shouldBe` []
