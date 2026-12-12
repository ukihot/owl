module Haraglide.LocaleSpec (spec) where

import Data.Maybe (fromJust)
import Data.Text (Text)
import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T

import Haraglide.Locale
import Haraglide.Plural


loc :: Text -> Locale
loc = fromJust . mkLocale


spec :: Spec
spec = do
    describe "Locale (FR-030)" do
        it "normalizes language to lowercase and region to uppercase" do
            localeTag <$> mkLocale "JA-jp" `shouldBe` Just "ja-JP"
            localeTag <$> mkLocale "en" `shouldBe` Just "en"
            localeTag <$> mkLocale "zh-hant-tw" `shouldBe` Just "zh-Hant-TW"
        it "rejects malformed tags" do
            mapM_
                (\t -> mkLocale t `shouldBe` Nothing)
                ["", "e", "en-", "-en", "en--US", "123", "en_US", "en US", "abcdefghi"]
        it "exposes the language subtag" do
            localeLanguage (loc "ja-JP") `shouldBe` "ja"
    describe "resolveLocale (FR-031)" do
        let
            available = [loc "en", loc "ja"]
            pref explicit env fallback =
                LocalePreference explicit env fallback
        it "prefers the explicit setting" do
            resolveLocale available (pref (Just (loc "ja")) [loc "en"] (loc "en"))
                `shouldBe` loc "ja"
        it "falls back to environment candidates in order" do
            resolveLocale available (pref Nothing [loc "fr", loc "ja"] (loc "en"))
                `shouldBe` loc "ja"
        it "matches by language when the region differs" do
            resolveLocale available (pref Nothing [loc "ja-JP"] (loc "en"))
                `shouldBe` loc "ja"
        it "prefers an exact match over a language match" do
            resolveLocale
                [loc "en", loc "en-GB"]
                (pref Nothing [loc "en-GB"] (loc "en"))
                `shouldBe` loc "en-GB"
        it "returns the fallback when nothing matches" do
            resolveLocale available (pref Nothing [loc "fr"] (loc "en"))
                `shouldBe` loc "en"
        it "always returns an available locale or the fallback" $
            property \(NonEmpty tags) -> do
                let
                    candidates = [l | t <- tags, Just l <- [mkLocale (T.pack t)]]
                    result =
                        resolveLocale
                            available
                            (pref Nothing candidates (loc "en"))
                result `elem` (loc "en" : available)
    describe "parseAcceptLanguage (FR-032)" do
        it "orders by quality value" do
            map localeTag (parseAcceptLanguage "ja-JP, ja;q=0.9, en;q=0.8")
                `shouldBe` ["ja-JP", "ja", "en"]
        it "drops q=0 and malformed entries" do
            map localeTag (parseAcceptLanguage "fr;q=0, !!, en")
                `shouldBe` ["en"]
        it "handles empty input" do
            parseAcceptLanguage "" `shouldBe` []
        it "drops out-of-range quality values" do
            map localeTag (parseAcceptLanguage "fr;q=2, de;q=NaN, en;q=0.5")
                `shouldBe` ["en"]
    describe "plural categories (FR-033)" do
        it "classifies English cardinals" do
            pluralCategory (loc "en") 1 `shouldBe` Just One
            pluralCategory (loc "en") (-1) `shouldBe` Just One
            pluralCategory (loc "en") 0 `shouldBe` Just Other
            pluralCategory (loc "en") 2 `shouldBe` Just Other
        it "classifies Japanese cardinals" do
            mapM_
                (\n -> pluralCategory (loc "ja") n `shouldBe` Just Other)
                [0, 1, 2, 100]
        it "returns Nothing for locales without a built-in table" do
            pluralCategory (loc "fr") 1 `shouldBe` Nothing
            pluralCategoriesFor (loc "fr") `shouldBe` Nothing
        it "lists required categories per locale" do
            pluralCategoriesFor (loc "en") `shouldBe` Just [One, Other]
            pluralCategoriesFor (loc "ja") `shouldBe` Just [Other]
