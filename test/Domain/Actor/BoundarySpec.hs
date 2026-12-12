{- | 本人確認の信頼境界（設計書 6.25.10）。

ドメイン層はパスキーの実装（hasskey）を知らない。検証済みの事実 'Domain.Actor.Assertion' を作れるのは
基盤（'Infrastructure.Passkey'）だけで、他の本番コードはその構成子を import しない。
-}
module Domain.Actor.BoundarySpec (spec) where

import Control.Monad (forM)
import Data.List (isPrefixOf)
import System.FilePath (splitDirectories)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Support.SourceFiles (haskellFiles)


importsOf :: String -> [String]
importsOf source =
    [ name
    | line <- lines source
    , ("import" : rest) <- [words line]
    , name : _ <- [dropWhile (`elem` ["qualified", "{-#", "SOURCE", "#-}"]) rest]
    ]


-- | ディレクトリの下のファイルごとの import。
importsUnder :: FilePath -> IO [([String], [String])]
importsUnder dir = do
    files <- haskellFiles dir
    forM files \file -> do
        source <- T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file
        pure (splitDirectories file, importsOf source)


spec :: Spec
spec = describe "本人確認の信頼境界（6.25.10）" $ do
    it "FR-ACT-004 ドメイン層は hasskey を import しない" $ do
        found <- importsUnder "src/Domain"
        length found `shouldSatisfy` (> 50)
        [(file, m) | (file, ms) <- found, m <- ms, "Hasskey" `isPrefixOf` m] `shouldBe` []

    it "AU3 検証済みのパスキーの事実を作れるのは基盤の Passkey だけ" $ do
        found <- importsUnder "src"
        let
            allowed =
                [ ["src", "Domain", "Actor", "Approval.hs"]
                , ["src", "Infrastructure", "Passkey.hs"]
                ]
            offenders = [file | (file, ms) <- found, "Domain.Actor.Assertion" `elem` ms, file `notElem` allowed]
        any
            ( \(file, ms) -> file == ["src", "Domain", "Actor", "Approval.hs"] && "Domain.Actor.Assertion" `elem` ms
            )
            found
            `shouldBe` True
        offenders `shouldBe` []
