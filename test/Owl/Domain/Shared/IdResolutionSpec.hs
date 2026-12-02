-- | 短縮 ID の解決（設計書 5.2）。誤った仕訳・証憑を参照しないことが最優先（FR-TRC-001, UX-015）。
module Owl.Domain.Shared.IdResolutionSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Word (Word64)
import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Id
import Owl.Domain.Shared.IdResolution


je :: Word64 -> Word64 -> Id 'KJournal
je a b = Id (UUID.fromWords64 a b)


-- 末尾 8 桁 "deadbeef" が衝突する、正式 ID の異なる 2 件
collideA, collideB, other :: Id 'KJournal
collideA = je 0x0195a3e81b2c7d40 0x8e6f0000deadbeef
collideB = je 0x0195a3e81b2c7d41 0x9a1b1111deadbeef
other = je 0x0195a3e81b2c7d42 0x8e6f9a1bf03d9a1c


known :: [Id 'KJournal]
known = [collideA, collideB, other]


spec :: Spec
spec = do
    describe "resolveId 正常系" $ do
        it "resolves a unique display form" $ resolveId "JE-f03d9a1c" known `shouldBe` Resolved other
        it "resolves a unique suffix of 6 hex digits" $ resolveId "3d9a1c" known `shouldBe` Resolved other
        it "resolves the full canonical UUID" $
            resolveId (UUID.toText (uuidOf collideA)) known `shouldBe` Resolved collideA
        it "is case-insensitive for hex digits" $ resolveId "JE-F03D9A1C" known `shouldBe` Resolved other
        it "a longer suffix disambiguates a colliding display id" $
            resolveId "0000deadbeef" known `shouldBe` Resolved collideA

    describe "resolveId 異常系：短縮 ID の衝突は曖昧として拒否する" $ do
        it "rejects a display form shared by two different full ids" $
            resolveId "JE-deadbeef" known `shouldBe` Ambiguous [collideA, collideB]
        it "rejects a bare suffix shared by two ids" $
            resolveId "adbeef" known `shouldBe` Ambiguous [collideA, collideB]
        it "every shared suffix length (6, 7, 8) is Ambiguous, never Resolved" $
            [resolveId (lastHex k collideA) known | k <- [6, 7, 8 :: Int]]
                `shouldBe` replicate 3 (Ambiguous [collideA, collideB])
        it "property: a suffix is Resolved only when exactly one known id has it" $
            property $ \(ws :: [(Word64, Word64)]) (k0 :: Int) ->
                let
                    ids = nubOrd (known <> [je a b | (a, b) <- ws]) -- 既知の ID は集合なので重複しない
                    k = 6 + k0 `mod` 27
                in
                    conjoin
                        [ case resolveId (lastHex k i) ids of
                            Resolved j -> j === i .&&. length (filter ((== lastHex k i) . lastHex k) ids) === 1
                            Ambiguous js -> property (length js >= 2 && i `elem` js)
                            unexpected -> counterexample (show unexpected) False
                        | i <- ids
                        ]

    describe "resolveId 異常系：入力の誤り" $ do
        it "rejects an unknown suffix" $ resolveId "JE-00000000" known `shouldBe` NotFound
        it "rejects an unknown full UUID" $
            resolveId "0195a3e8-1b2c-7d40-8e6f-000000000000" known `shouldBe` NotFound
        it "rejects a suffix shorter than 6 digits" $ resolveId "beef" known `shouldBe` TooShort
        it "rejects the prefix of another kind" $ resolveId "DEC-f03d9a1c" known `shouldBe` WrongKind "DEC"
        it "rejects non-hex characters" $ resolveId "JE-f03d9a1z" known `shouldBe` Malformed
        it "rejects empty input" $ resolveId "" known `shouldBe` Malformed
        it "rejects path traversal" $ resolveId "../../tx" known `shouldBe` Malformed
        it "resolves nothing when no ids are known" $
            resolveId "JE-f03d9a1c" ([] :: [Id 'KJournal]) `shouldBe` NotFound

    describe "displayIdAmong：衝突した識別子だけ表示桁を増やす" $ do
        it "uses 8 digits when unique" $ displayIdAmong known other `shouldBe` "JE-f03d9a1c"
        it "extends colliding ids until unique" $ do
            displayIdAmong known collideA `shouldBe` "JE-0deadbeef"
            displayIdAmong known collideB `shouldBe` "JE-1deadbeef"
        it "property: the display form of every id resolves back to that id" $
            property $ \(ws :: [(Word64, Word64)]) ->
                let
                    ids = known <> [je a b | (a, b) <- ws]
                in
                    conjoin
                        [resolveId (displayIdAmong ids i) ids === Resolved i | i <- ids, length (filter (== i) ids) == 1]


uuidOf :: Id k -> UUID.UUID
uuidOf (Id u) = u


lastHex :: Int -> Id k -> T.Text
lastHex k (Id u) = T.takeEnd k (T.filter (/= '-') (UUID.toText u))
