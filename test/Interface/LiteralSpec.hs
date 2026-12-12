{- | プレゼンテーション層に文字列・文字のリテラルを書かない（UX-019）。

画面の文言は @messages/@ の JSON 定義（haraglide 生成関数）に、入力する語は
'Interface.Catalog.Token' に置く。検査対象は Controller・Presenter・View に加え、
Interface 直下の Forms・Maintenance・Tui（文言経路の穴だった箇所）。
CLI オプション名（@--name@ 等）と環境変数名（@OWL_LANG@ 等）は散文でなく
構文なので許容する。Catalog 配下（生成スプライスとラッパー）と Cli（構文の
定義そのもの）・Preferences（保存形式のキー）は対象外。
-}
module Interface.LiteralSpec (spec) where

import Control.Monad (forM)
import Data.Char (isAlphaNum, isLower, isUpper)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Support.SourceFiles (haskellFiles)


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
            '"' : rest -> case string n [] rest of
                (content, n', remaining)
                    | isSyntaxLiteral content -> go n' '"' remaining
                    | otherwise -> n : go n' '"' remaining
            '\'' : rest
                | not (isIdent prev)
                , Just remaining <- charLiteral rest ->
                    n : go n '\'' remaining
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
        string n acc = \case
            [] -> (reverse acc, n, [])
            '\\' : c : rest -> string n (c : acc) rest
            '"' : rest -> (reverse acc, n, rest)
            '\n' : rest -> string (n + 1) acc rest
            c : rest -> string n (c : acc) rest
        -- 散文でなく構文のリテラル：CLI オプション名と環境変数名
        isSyntaxLiteral content =
            isOptionName content || isEnvironmentName content
        isOptionName = \case
            '-' : '-' : rest ->
                not (null rest) && all (\c -> isLower c || c == '-') rest
            _ -> False
        isEnvironmentName content =
            not (null content)
                && all (\c -> isUpper c || c == '_' || (c >= '0' && c <= '9')) content
        charLiteral = \case
            '\\' : rest -> case break (== '\'') rest of
                (escape, _ : remaining) | length escape <= 4 -> Just remaining
                _ -> Nothing
            c : '\'' : remaining | c /= '\n' -> Just remaining
            _ -> Nothing


spec :: Spec
spec = do
    describe "literalLines" $ do
        it "finds string and character literals" $ do
            literalLines "x = \"a\"" `shouldBe` [1]
            literalLines "y = 1\nx = ' '" `shouldBe` [2]
            literalLines "x = '\\t'" `shouldBe` [1]
            literalLines "x = \"a \\\" -- b\"" `shouldBe` [1]
            literalLines "x = 1 -->> \"a\"" `shouldBe` [1]
        it "allows syntax literals (option and environment names) only" $ do
            literalLines "x = \"--name\"" `shouldBe` []
            literalLines "x = \"OWL_LANG\"" `shouldBe` []
            literalLines "x = \"hello\"" `shouldBe` [1]
            literalLines "x = \"--Hello\"" `shouldBe` [1]
        it "ignores comments, primes and promoted constructors" $ do
            literalLines "-- \"a\"\n{- 'b' {- \"c\" -} -}\n-- | x" `shouldBe` []
            literalLines "f' x' = x'\ntype T = 'True" `shouldBe` []
    describe "the presentation layer" $
        it "UX-019 has no prose literal in the presentation layer" $ do
            files <-
                (++)
                    <$> ( concat
                            <$> mapM
                                (haskellFiles . ("src/Interface" </>))
                                ["Controller", "Presenter", "View"]
                        )
                    <*> pure
                        [ "src/Interface/Forms.hs"
                        , "src/Interface/Maintenance.hs"
                        , "src/Interface/Tui.hs"
                        ]
            length files `shouldSatisfy` (> 10)
            found <- forM files \file -> do
                source <- T.unpack . TE.decodeUtf8Lenient <$> BS.readFile file
                pure [(file, n) | n <- literalLines source]
            concat found `shouldBe` []
