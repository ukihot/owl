-- | 利用者設定：言語・カラーテーマ・通信の表示の秒数（設計書 11.7.2, NFR-REL-005）。
module Interface.PreferencesSpec (spec) where

import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS

import Interface.Catalog.Language (Language (..))
import Interface.Preferences
import Support.TempDir (withTempDir)


spec :: Spec
spec = describe "Preferences" $ do
    it "starts in English with the phosphor theme and six-second lines" $
        defaultPreferences `shouldBe` Preferences English Phosphor 6 Nothing
    it "offers the default duration among the choices, in ascending order" $ do
        prefPulseSeconds defaultPreferences `elem` pulseChoices `shouldBe` True
        and (zipWith (<) pulseChoices (drop 1 pulseChoices)) `shouldBe` True
    it "uses the defaults when nothing has been saved yet" $ withTempDir \dir ->
        loadPreferences (dir </> "settings.json") `shouldReturn` Right defaultPreferences
    it "reads back what it saved, creating the folder" $ withTempDir \dir -> do
        let
            file = dir </> "owl" </> "settings.json"
            chosen = Preferences Japanese Amber 15 (Just "actor-id")
        savePreferences file chosen `shouldReturn` Right ()
        loadPreferences file `shouldReturn` Right chosen
    it "every language and theme survives a round trip" $ withTempDir \dir -> do
        let
            file = dir </> "settings.json"
            every =
                [ Preferences l t s Nothing
                | l <- [minBound .. maxBound]
                , t <- [minBound .. maxBound]
                , s <- pulseChoices
                ]
        length every `shouldBe` 2 * 4 * 8
        mapM_
            ( \p -> do
                savePreferences file p `shouldReturn` Right ()
                loadPreferences file `shouldReturn` Right p
            )
            every
    it "NFR-REL-005 reports an unreadable file instead of silently using the defaults" $ withTempDir \dir -> do
        let
            file = dir </> "settings.json"
        mapM_
            ( \bytes -> do
                BS.writeFile file bytes
                loadPreferences file `shouldReturn` Left (PreferencesUnreadable file)
            )
            [ "not json"
            , "{\"version\":1,\"language\":\"fr\",\"theme\":\"phosphor\",\"pulseSeconds\":6}"
            , "{\"version\":1,\"language\":\"en\",\"theme\":\"neon\",\"pulseSeconds\":6}"
            , "{\"version\":1,\"language\":\"en\",\"theme\":\"phosphor\",\"pulseSeconds\":7}"
            , "{\"version\":2,\"language\":\"en\",\"theme\":\"phosphor\",\"pulseSeconds\":6}"
            ]
    it "NFR-REL-005 reports a file it cannot write" $ withTempDir \dir -> do
        let
            blocker = dir </> "blocker"
        BS.writeFile blocker "a file where the folder should be"
        savePreferences (blocker </> "settings.json") defaultPreferences
            `shouldReturn` Left (PreferencesNotSaved (blocker </> "settings.json"))
    describe "resolveLanguage (DEC-020)" $ do
        it "prefers the saved setting over the environment" $ do
            resolveLanguage (Just English) ["ja_JP.UTF-8"] `shouldBe` English
            resolveLanguage (Just Japanese) ["en_US.UTF-8"] `shouldBe` Japanese
        it "uses the environment when nothing is saved" $ do
            resolveLanguage Nothing ["ja"] `shouldBe` Japanese
            resolveLanguage Nothing ["ja_JP.UTF-8"] `shouldBe` Japanese
            resolveLanguage Nothing ["en", "ja"] `shouldBe` English
            resolveLanguage Nothing ["fr_FR.UTF-8", "ja"] `shouldBe` Japanese
        it "falls back to English for unknown or empty environments" $ do
            resolveLanguage Nothing [] `shouldBe` English
            resolveLanguage Nothing ["C", "POSIX"] `shouldBe` English
            resolveLanguage Nothing [""] `shouldBe` English
