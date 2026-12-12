module Haraglide.JsonSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Haraglide.Internal.Json (JVal (..), ParseError (..), parseJson, parseJsonAtPath)


spec :: Spec
spec = describe "JSON parser" do
    it "FR-001 parses nested objects and strings" do
        parseJson "{\"a\":{\"b\":\"c\"}}"
            `shouldBe` Right (JObj [("a", JObj [("b", JStr "c")])])
    it "preserves duplicate keys for the model layer to reject" do
        parseJson "{\"a\":\"1\",\"a\":\"2\"}"
            `shouldBe` Right (JObj [("a", JStr "1"), ("a", JStr "2")])
    it "rejects trailing content" do
        parseJson "{} x" `shouldSatisfy` isLeft
    it "rejects unescaped control characters in strings" do
        parseJson "\"a\USb\"" `shouldSatisfy` isLeft
    it "decodes escapes and surrogate pairs" do
        parseJson "\"a\\n\\u3053\\ud83d\\ude00\""
            `shouldBe` Right (JStr "a\n\x3053\x1F600")
    it "rejects lone surrogates" do
        parseJson "\"\\ud83d x\"" `shouldSatisfy` isLeft
    it "rejects invalid UTF-8 with an offset (NFR-025)" do
        case parseJson (BS.pack [0x22, 0xFF, 0x22]) of
            Left err -> parseErrorOffset err `shouldBe` 1
            Right _ -> expectationFailure "expected a parse error"
    it "parses numbers, booleans, null and arrays as other values" do
        parseJson "{\"n\":-1.5e3,\"b\":true,\"z\":null,\"a\":[1,\"x\"]}"
            `shouldBe` Right
                ( JObj
                    [ ("n", JOther)
                    , ("b", JOther)
                    , ("z", JOther)
                    , ("a", JOther)
                    ]
                )
    it "rejects malformed numbers" do
        parseJson "{\"n\":01}" `shouldSatisfy` isLeft
        parseJson "{\"n\":1.}" `shouldSatisfy` isLeft
    it "accepts a UTF-8 BOM and CRLF whitespace (NFR-024)" do
        parseJson (BS.pack [0xEF, 0xBB, 0xBF] <> "{\r\n\"a\": \"b\"\r\n}")
            `shouldBe` Right (JObj [("a", JStr "b")])
    it "rejects excessively deep nesting instead of overflowing" do
        let
            deep = BS.replicate 600 0x5B <> BS.replicate 600 0x5D
        parseJson deep `shouldSatisfy` isLeft
    it "parses only the subtree at a path, skipping siblings" do
        parseJsonAtPath
            ["ns"]
            "{\"other\":{\"deep\":[1,{\"x\":\"y\\\"z\"}]},\"ns\":{\"a\":\"b\"},\"tail\":{\"c\":\"d\"}}"
            `shouldBe` Right (JObj [("a", JStr "b")])
    it "reports a missing namespace key" do
        parseJsonAtPath ["nope"] "{\"ns\":{}}" `shouldSatisfy` isLeft
    it "skips strings containing braces and escaped quotes" do
        parseJsonAtPath
            ["ns"]
            "{\"other\":\"}{\\\"\",\"ns\":{\"a\":\"b\"}}"
            `shouldBe` Right (JObj [("a", JStr "b")])
    it "rejects duplicate namespace keys when descending" do
        parseJsonAtPath ["ns"] "{\"ns\":{\"a\":1},\"ns\":{\"b\":2}}"
            `shouldSatisfy` isLeft
        parseJsonAtPath ["ns"] "{\"x\":1,\"x\":2,\"ns\":{\"a\":1}}"
            `shouldSatisfy` isLeft
    it "round-trips arbitrary unicode strings through escaping" $
        property \(PrintableString s) -> do
            let
                txt = T.pack s
                escaped = T.concatMap escapeChar txt
            parseJson (TE.encodeUtf8 ("\"" <> escaped <> "\""))
                === Right (JStr txt)


isLeft :: Either a b -> Bool
isLeft = \case
    Left _ -> True
    Right _ -> False


escapeChar :: Char -> T.Text
escapeChar = \case
    '"' -> "\\\""
    '\\' -> "\\\\"
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    c
        | c < '\x20' -> T.pack ("\\u" <> pad (showHex' (fromEnum c)))
        | otherwise -> T.singleton c
    where
        pad h = replicate (4 - length h) '0' <> h


showHex' :: Int -> String
showHex' 0 = "0"
showHex' n = go n ""
    where
        go 0 acc = acc
        go m acc = go (m `div` 16) (digit (m `mod` 16) : acc)
        digit d = "0123456789abcdef" !! d
