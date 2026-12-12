module Haraglide.GeneratedSpec (spec) where

import Data.Maybe (fromJust)
import Test.Hspec
import Test.QuickCheck

import Haraglide.Catalog (lookupMessage, mkMessageKey)
import Haraglide.Locale (mkLocale)
import Haraglide.Segment (Segment (..), renderSegments)

import Messages.App qualified as App
import Messages.Dispatch qualified as Dispatch
import Messages.En qualified as En
import Messages.Ja qualified as Ja


spec :: Spec
spec = do
    describe "generated locale modules" do
        it "FR-001/FR-004 generates typed functions from namespaces" do
            En.appTitle `shouldBe` "Haraglide"
            Ja.appTitle `shouldBe` "ハラグライド"
            En.greeting "yu" `shouldBe` "Hello, yu!"
            Ja.greeting "yu" `shouldBe` "こんにちは、yuさん！"
        it "FR-012 branches on plural category" do
            En.inbox 1 `shouldBe` "1 message"
            En.inbox 0 `shouldBe` "0 messages"
            En.inbox 5 `shouldBe` "5 messages"
            Ja.inbox 1 `shouldBe` "1 件のメッセージ"
        it "FR-013 branches on select with a default" do
            En.status "open" `shouldBe` "Open"
            En.status "whatever" `shouldBe` "Unknown"
            Ja.status "closed" `shouldBe` "閉じています"
        it "FR-017 renders escaped braces literally" do
            En.braces `shouldBe` "Use {name} literally"
        it "FR-015 uses the fallback text and lists fallback keys (FR-026)" do
            Ja.onlyEnglish `shouldBe` "Not translated yet"
            Ja.fallbackKeys `shouldBe` ["onlyEnglish"]
            En.fallbackKeys `shouldBe` []
        it "FR-035 returns structured segments" do
            En.greetingSegments "yu"
                `shouldBe` [ TextSegment "Hello, "
                           , PlaceholderSegment "name" "yu"
                           , TextSegment "!"
                           ]
            renderSegments (En.greetingSegments "yu") `shouldBe` En.greeting "yu"
        it "segment rendering agrees with the plain function" $
            property \name ->
                renderSegments (En.inboxSegments name) === En.inbox name
    describe "namespace-sharded generation" do
        it "generates only the selected namespace with relative names" do
            App.title `shouldBe` "ハラグライド"
    describe "generated dispatcher (FR-006)" do
        it "dispatches on the explicit locale value" do
            Dispatch.greeting (fromJust (mkLocale "ja")) "yu"
                `shouldBe` "こんにちは、yuさん！"
            Dispatch.greeting (fromJust (mkLocale "en")) "yu"
                `shouldBe` "Hello, yu!"
        it "returns base-locale text for unknown locales (Q-09)" do
            Dispatch.greeting (fromJust (mkLocale "fr")) "yu"
                `shouldBe` "Hello, yu!"
    describe "dynamic catalog access (FR-036)" do
        it "looks messages up by key with named parameters" do
            lookupMessage
                En.catalog
                (fromJust (mkMessageKey "greeting"))
                [("name", "yu")]
                `shouldBe` Just "Hello, yu!"
        it "returns Nothing for unknown keys and missing parameters" do
            lookupMessage En.catalog (fromJust (mkMessageKey "nope")) []
                `shouldBe` Nothing
            lookupMessage En.catalog (fromJust (mkMessageKey "greeting")) []
                `shouldBe` Nothing
        it "handles plural messages dynamically" do
            lookupMessage
                En.catalog
                (fromJust (mkMessageKey "inbox"))
                [("count", "1")]
                `shouldBe` Just "1 message"
            lookupMessage
                En.catalog
                (fromJust (mkMessageKey "inbox"))
                [("count", "many")]
                `shouldBe` Nothing
