module Haraglide.LoadSpec (spec) where

import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import System.IO.Error
    ( ioeGetErrorString
    , mkIOError
    , permissionErrorType
    )
import Test.Hspec

import Haraglide.Internal.Load
    ( catalogPath
    , readCatalogFile
    , renderReadError
    )


spec :: Spec
spec = do
    describe "catalog file loading (FR-001, NFR-010)" do
        it "builds the <directory>/<locale>.json path" do
            catalogPath "messages" "ja"
                `shouldBe` Right "messages/ja.json"
            catalogPath "messages" "zh-Hant-TW"
                `shouldBe` Right "messages/zh-Hant-TW.json"
        it "rejects an empty locale instead of looking for .json" do
            catalogPath "messages" ""
                `shouldSatisfy` isLeftContaining "empty"
        it "rejects path separators and parent references in the locale" do
            catalogPath "messages" "../ja"
                `shouldSatisfy` isLeftContaining "../ja"
            catalogPath "messages" "en/US"
                `shouldSatisfy` isLeftContaining "en/US"
            catalogPath "messages" "en\\US"
                `shouldSatisfy` isLeftContaining "en\\\\US"
        it "reports a missing file with the locale and the path searched" do
            result <-
                readCatalogFile
                    "ja"
                    "test/fixtures/no-such-directory/ja.json"
            result
                `shouldSatisfy` isLeftContaining
                    "cannot find message definitions for locale \"ja\""
            result
                `shouldSatisfy` isLeftContaining
                    "test/fixtures/no-such-directory/ja.json"
            result
                `shouldSatisfy` isLeftContaining "settingsDirectory"
        it "reports a missing file in an existing directory" do
            result <- readCatalogFile "fr" "test/fixtures/messages/fr.json"
            result
                `shouldSatisfy` isLeftContaining
                    "cannot find message definitions for locale \"fr\""
        it "reports a directory where the JSON file should be" do
            result <- readCatalogFile "en" "test/fixtures/messages"
            result
                `shouldSatisfy` isLeftContaining
                    "cannot read message definitions for locale \"en\""
            result
                `shouldSatisfy` isLeftContaining "test/fixtures/messages"
        it "reads an existing catalog file (completeness, NFR-031)" do
            result <- readCatalogFile "en" "test/fixtures/messages/en.json"
            result `shouldSatisfy` isRightContaining "greeting"
        it "renders permission errors with locale, path, and reason" do
            let
                err =
                    mkIOError
                        permissionErrorType
                        "readCatalogFile"
                        Nothing
                        (Just "messages/ja.json")
                rendered = renderReadError "ja" "messages/ja.json" err
            rendered
                `shouldSatisfy` isInfixOf
                    "cannot read message definitions for locale \"ja\""
            rendered `shouldSatisfy` isInfixOf "messages/ja.json"
            rendered
                `shouldSatisfy` isInfixOf (ioeGetErrorString err)

    describe "locale file-name hardening" do
        it "rejects locales with characters outside a locale tag" do
            catalogPath "messages" "C:ja" `shouldSatisfy` isLeft
            catalogPath "messages" "ja:evil" `shouldSatisfy` isLeft
            catalogPath "messages" "ja|evil" `shouldSatisfy` isLeft
            catalogPath "messages" "-ja" `shouldSatisfy` isLeft
            catalogPath "messages" "ja-" `shouldSatisfy` isLeft
        it "rejects Windows device names as locales" do
            catalogPath "messages" "con" `shouldSatisfy` isLeft
            catalogPath "messages" "NUL" `shouldSatisfy` isLeft
            catalogPath "messages" "com1" `shouldSatisfy` isLeft
            catalogPath "messages" "Lpt9" `shouldSatisfy` isLeft
        it "still accepts ordinary and underscored locales (completeness)" do
            catalogPath "messages" "pt_BR"
                `shouldBe` Right "messages/pt_BR.json"
            catalogPath "messages" "zh-Hant-TW"
                `shouldBe` Right "messages/zh-Hant-TW.json"


isLeftContaining :: String -> Either String a -> Bool
isLeftContaining needle = \case
    Left message -> needle `isInfixOf` message
    Right _ -> False


isRightContaining :: String -> Either String ByteString -> Bool
isRightContaining needle = \case
    Right bytes -> needle `isInfixOf` show bytes
    Left _ -> False


isLeft :: Either String a -> Bool
isLeft = \case
    Left _ -> True
    Right _ -> False
