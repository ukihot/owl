module Haraglide.ModelSpec (spec) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Haraglide.Internal.Model


parse :: Text -> ByteString -> Either [CatalogError] CatalogDef
parse = parseCatalog


mustParse :: Text -> ByteString -> CatalogDef
mustParse locale src = case parseCatalogWith [] (locale == "en") locale src of
    Right def -> def
    Left errs -> error (T.unpack (T.intercalate "\n" (map renderCatalogError errs)))


errorsOf :: Text -> ByteString -> [Text]
errorsOf locale src = case parseCatalog locale src of
    Left errs -> map renderCatalogError errs
    Right _ -> []


validationErrors :: ByteString -> ByteString -> [Text]
validationErrors baseSrc targetSrc =
    map
        renderCatalogError
        (validateCatalog (mustParse "en" baseSrc) (mustParse "ja" targetSrc))


spec :: Spec
spec = do
    describe "catalog parsing" do
        it "FR-004 flattens namespaces into dotted paths" do
            let
                def = mustParse "en" "{\"a\":{\"b\":{\"text\":\"x\"}}}"
            Map.keys (catalogMessages def) `shouldBe` ["a.b"]
        it "FR-010/FR-017 parses placeholders and brace escapes" do
            let
                def =
                    mustParse
                        "en"
                        "{\"g\":{\"$params\":{\"name\":\"Text\"},\"text\":\"Hi {name} {{x}}\"}}"
            case Map.lookup "g" (catalogMessages def) of
                Just msg ->
                    messageBody msg
                        `shouldBe` TextBody
                            [LitPart "Hi ", HolePart "name", LitPart " {x}"]
                Nothing -> expectationFailure "message missing"
        it "FR-021 rejects undeclared placeholders" do
            errorsOf "en" "{\"g\":{\"text\":\"Hi {name}\"}}"
                `shouldSatisfy` any (T.isInfixOf "name")
        it "FR-021 rejects declared but unused parameters in the base locale" do
            errorsOf
                "en"
                "{\"g\":{\"$params\":{\"name\":\"Text\"},\"text\":\"Hi\"}}"
                `shouldSatisfy` (not . null)
        it "FR-024 rejects unknown reserved fields" do
            errorsOf "en" "{\"g\":{\"$commet\":\"typo\",\"text\":\"x\"}}"
                `shouldSatisfy` any (T.isInfixOf "$commet")
        it "FR-024 rejects keys that cannot become identifiers" do
            errorsOf "en" "{\"9lives\":{\"text\":\"x\"}}"
                `shouldSatisfy` (not . null)
            errorsOf "en" "{\"a b\":{\"text\":\"x\"}}"
                `shouldSatisfy` (not . null)
        it "FR-024 rejects function-name collisions after camelCase conversion" do
            errorsOf
                "en"
                "{\"foo-bar\":{\"text\":\"x\"},\"fooBar\":{\"text\":\"y\"}}"
                `shouldSatisfy` any (T.isInfixOf "fooBar")
        it "rejects mixing a message and a namespace in one object" do
            errorsOf "en" "{\"g\":{\"text\":\"x\",\"child\":{\"text\":\"y\"}}}"
                `shouldSatisfy` (not . null)
        it "FR-025 rejects duplicate keys" do
            errorsOf "en" "{\"g\":{\"text\":\"x\"},\"g\":{\"text\":\"y\"}}"
                `shouldSatisfy` any (T.isInfixOf "duplicate")
        it "rejects non-string message bodies" do
            errorsOf "en" "{\"g\":{\"text\":42}}"
                `shouldSatisfy` (not . null)
        it "rejects unknown parameter types" do
            errorsOf
                "en"
                "{\"g\":{\"$params\":{\"x\":\"Widget\"},\"text\":\"{x}\"}}"
                `shouldSatisfy` any (T.isInfixOf "Widget")
        it "accepts custom parameter types (FR-016)" do
            errorsOf
                "en"
                "{\"g\":{\"$params\":{\"d\":\"custom:Data.Time.Day\"},\"text\":\"{d}\"}}"
                `shouldBe` []
        it "rejects unmatched braces" do
            errorsOf "en" "{\"g\":{\"text\":\"Hi {\"}}"
                `shouldSatisfy` (not . null)
            errorsOf "en" "{\"g\":{\"text\":\"Hi }\"}}"
                `shouldSatisfy` (not . null)
        it "FR-025 collects multiple errors instead of stopping at the first" do
            length
                ( errorsOf
                    "en"
                    "{\"a\":{\"text\":\"{x}\"},\"b\":{\"text\":\"{y}\"}}"
                )
                `shouldSatisfy` (>= 2)
    describe "fundamental input shapes (NFR-010, NFR-030)" do
        it "rejects an empty file" do
            errorsOf "en" "" `shouldSatisfy` (not . null)
        it "rejects a whitespace-only file" do
            errorsOf "en" "  \n\t " `shouldSatisfy` (not . null)
        it "rejects a BOM-only file" do
            errorsOf "en" "\xEF\xBB\xBF" `shouldSatisfy` (not . null)
        it "rejects a top-level array" do
            errorsOf "en" "[{\"text\":\"x\"}]"
                `shouldSatisfy` any (T.isInfixOf "top level")
        it "rejects top-level string, number, boolean, and null" do
            errorsOf "en" "\"hello\"" `shouldSatisfy` (not . null)
            errorsOf "en" "42" `shouldSatisfy` (not . null)
            errorsOf "en" "true" `shouldSatisfy` (not . null)
            errorsOf "en" "null" `shouldSatisfy` (not . null)
        it "accepts an empty object as an empty catalog (completeness)" do
            errorsOf "en" "{}" `shouldBe` []
            Map.size (catalogMessages (mustParse "en" "{}")) `shouldBe` 0
        it "accepts a comment-only catalog (completeness)" do
            errorsOf "en" "{\"$comment\":\"nothing yet\"}" `shouldBe` []
    describe "plural and select definitions" do
        it "FR-012 requires the locale's plural categories" do
            errorsOf
                "en"
                "{\"i\":{\"$params\":{\"count\":\"Int\"},\"plural\":{\"param\":\"count\",\"forms\":{\"other\":\"x\"}}}}"
                `shouldSatisfy` any (T.isInfixOf "one")
        it "FR-022 rejects plural categories the locale does not have" do
            errorsOf
                "ja"
                "{\"i\":{\"$params\":{\"count\":\"Int\"},\"plural\":{\"param\":\"count\",\"forms\":{\"one\":\"x\",\"other\":\"y\"}}}}"
                `shouldSatisfy` any (T.isInfixOf "one")
        it "FR-033 rejects locales without a plural table" do
            errorsOf
                "fr"
                "{\"i\":{\"$params\":{\"count\":\"Int\"},\"plural\":{\"param\":\"count\",\"forms\":{\"other\":\"x\"}}}}"
                `shouldSatisfy` (not . null)
        it "rejects a plural parameter that is not an integer" do
            errorsOf
                "en"
                "{\"i\":{\"$params\":{\"count\":\"Text\"},\"plural\":{\"param\":\"count\",\"forms\":{\"one\":\"x\",\"other\":\"y\"}}}}"
                `shouldSatisfy` (not . null)
        it "FR-013 requires $default in select forms" do
            errorsOf
                "en"
                "{\"s\":{\"$params\":{\"state\":\"Text\"},\"select\":{\"param\":\"state\",\"forms\":{\"open\":\"Open\"}}}}"
                `shouldSatisfy` any (T.isInfixOf "$default")
    describe "cross-locale validation" do
        let
            base = "{\"g\":{\"$params\":{\"name\":\"Text\"},\"text\":\"Hi {name}\"}}"
        it "FR-020 reports missing keys" do
            validationErrors base "{}"
                `shouldSatisfy` any (T.isInfixOf "g")
        it "FR-020 reports extra keys" do
            validationErrors
                base
                "{\"g\":{\"text\":\"x\"},\"extra\":{\"text\":\"y\"}}"
                `shouldSatisfy` any (T.isInfixOf "extra")
        it "FR-015 accepts an explicit fallback declaration" do
            validationErrors base "{\"g\":{\"$fallback\":\"en\"}}"
                `shouldBe` []
        it "FR-015 rejects fallback to a non-base locale" do
            validationErrors base "{\"g\":{\"$fallback\":\"fr\"}}"
                `shouldSatisfy` (not . null)
        it "allows omitting a placeholder in translation" do
            validationErrors base "{\"g\":{\"text\":\"Hi\"}}"
                `shouldBe` []
        it "FR-021 rejects mismatched $params in translation" do
            validationErrors
                base
                "{\"g\":{\"$params\":{\"name\":\"Int\"},\"text\":\"{name}\"}}"
                `shouldSatisfy` (not . null)
        it "FR-023 rejects message-kind mismatches" do
            validationErrors
                base
                "{\"g\":{\"select\":{\"param\":\"name\",\"forms\":{\"$default\":\"x\"}}}}"
                `shouldSatisfy` (not . null)
        it "accepts a valid translation (completeness, NFR-031)" do
            validationErrors base "{\"g\":{\"text\":\"Hi {name}\"}}"
                `shouldBe` []
    describe "identifier conversion" do
        it "camelCases namespace paths" do
            functionNameFor ["account", "balance-now"] `shouldBe` "accountBalanceNow"
            functionNameFor ["app", "title"] `shouldBe` "appTitle"
        it "escapes Haskell keywords" do
            functionNameFor ["type"] `shouldBe` "type'"
        it "is deterministic for arbitrary valid keys" $
            property \(NonEmpty segs) -> do
                let
                    valid = [T.pack s | s <- segs, isValidKey (T.pack s)]
                not (null valid) ==>
                    functionNameFor valid === functionNameFor valid

    describe "security hardening (untrusted catalog input)" do
        it "FR-025 rejects duplicate keys inside $params" do
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"x\":\"Int\",\"x\":\"Text\"},\"text\":\"{x}\"}}"
                `shouldSatisfy` any (T.isInfixOf "duplicate")
        it "FR-025 rejects duplicate keys inside plural and select" do
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"x\":\"Text\"},\"select\":{\"param\":\"x\",\"forms\":{\"$default\":\"d\",\"$default\":\"e\"}}}}"
                `shouldSatisfy` any (T.isInfixOf "duplicate")
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"n\":\"Int\"},\"plural\":{\"param\":\"n\",\"param\":\"n\",\"forms\":{\"one\":\"a\",\"other\":\"b\"}}}}"
                `shouldSatisfy` any (T.isInfixOf "duplicate")
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"n\":\"Int\"},\"plural\":{\"param\":\"n\",\"forms\":{\"one\":\"a\",\"one\":\"b\",\"other\":\"c\"}}}}"
                `shouldSatisfy` any (T.isInfixOf "duplicate")
        it "FR-015 rejects $fallback in the base locale itself" do
            errorsOf "en" "{\"a\":{\"$fallback\":\"en\"}}"
                `shouldSatisfy` any (T.isInfixOf "$fallback")
        it "rejects custom types that are not qualified type names" do
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"x\":\"custom:Foo) -> IO ()\"},\"text\":\"{x}\"}}"
                `shouldSatisfy` (not . null)
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"x\":\"custom:lowercase\"},\"text\":\"{x}\"}}"
                `shouldSatisfy` (not . null)
            errorsOf
                "en"
                "{\"a\":{\"$params\":{\"x\":\"custom:Data.Time.Day\"},\"text\":\"{x}\"}}"
                `shouldBe` []
        it "escapes control characters in rendered errors (no log injection)" do
            let
                errs =
                    errorsOf
                        "en"
                        "{\"a\":{\"text\":\"hi\",\"\\u001b[31m\\nFAKE\":\"x\"}}"
            errs `shouldSatisfy` (not . null)
            errs `shouldSatisfy` all (not . T.any (\c -> c < ' ' || c == '\DEL'))
        it "does not retain translator comments in the parsed model" do
            let
                def =
                    mustParse
                        "en"
                        "{\"a\":{\"$comment\":\"SECRET-NOTE\",\"$context\":\"SECRET-CTX\",\"text\":\"hi\"}}"
            show def `shouldSatisfy` (not . T.isInfixOf "SECRET" . T.pack)
