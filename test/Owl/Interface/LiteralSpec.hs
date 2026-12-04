{- | プレゼンテーション層（Controller・Presenter・View）に文字列・文字のリテラルを書かない（UX-019）。

画面の文言は 'Owl.Interface.Catalog' の言語ごとの関数に、入力する語は 'Owl.Interface.Catalog.Token' に置く。
-}
module Owl.Interface.LiteralSpec (spec) where

import Control.Monad (filterM, forM)
import Data.Char (isAlphaNum)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


-- | 文字列・文字のリテラルがある行の番号（コメントの中は除く）。
literalLines :: String -> [Int]
literalLines = go 1 ' '
    where
        go :: Int -> Char -> String -> [Int]
        go n prev = \case
            [] -> []
            '\n' : rest -> go (n + 1) '\n' rest
            '{' : '-' : rest -> block n (1 :: Int) rest
            '-' : '-' : rest
                | isComment rest -> go n '\n' (dropWhile (/= '\n') rest)
            '"' : rest -> n : string n rest
            '\'' : rest
                | not (isIdent prev)
                , Just after <- charLiteral rest ->
                    n : go n '\'' after
            c : rest -> go n c rest
        -- 「--」の後に記号が続けば演算子
        isComment rest = case dropWhile (== '-') rest of
            c : _ -> c `notElem` symbols
            [] -> True
        symbols = "!#$%&*+./<=>?@\\^|~:" :: String
        isIdent c = isAlphaNum c || c `elem` ("_'" :: String)
        block n depth = \case
            [] -> []
            '\n' : rest -> block (n + 1) depth rest
            '-' : '}' : rest
                | depth == 1 -> go n ' ' rest
                | otherwise -> block n (depth - 1) rest
            '{' : '-' : rest -> block n (depth + 1) rest
            _ : rest -> block n depth rest
        string n = \case
            [] -> []
            '\\' : _ : rest -> string n rest
            '"' : rest -> go n '"' rest
            '\n' : rest -> string (n + 1) rest
            _ : rest -> string n rest
        charLiteral = \case
            '\\' : rest -> case break (== '\'') rest of
                (escape, _ : after) | length escape <= 4 -> Just after
                _ -> Nothing
            c : '\'' : after | c /= '\n' -> Just after
            _ -> Nothing


haskellFiles :: FilePath -> IO [FilePath]
haskellFiles dir = do
    entries <- map (dir </>) <$> listDirectory dir
    dirs <- filterM doesDirectoryExist entries
    nested <- concat <$> mapM haskellFiles dirs
    pure (filter ((== ".hs") . takeExtension) entries <> nested)


spec :: Spec
spec = do
    describe "literalLines" $ do
        it "finds string and character literals" $ do
            literalLines "x = \"a\"" `shouldBe` [1]
            literalLines "y = 1\nx = ' '" `shouldBe` [2]
            literalLines "x = '\\t'" `shouldBe` [1]
            literalLines "x = \"a \\\" -- b\"" `shouldBe` [1]
            literalLines "x = 1 -->> \"a\"" `shouldBe` [1]
        it "ignores comments, primes and promoted constructors" $ do
            literalLines "-- \"a\"\n{- 'b' {- \"c\" -} -}\n-- | x" `shouldBe` []
            literalLines "f' x' = x'\ntype T = 'True" `shouldBe` []
    describe "the presentation layer" $
        it "UX-019 has no string or character literal in Controller, Presenter or View" $ do
            files <-
                concat
                    <$> mapM (haskellFiles . ("src/Owl/Interface" </>)) ["Controller", "Presenter", "View"]
            length files `shouldSatisfy` (> 10)
            found <- forM files \file -> do
                source <- T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file
                pure [(file, n) | n <- literalLines source]
            concat found `shouldBe` []
