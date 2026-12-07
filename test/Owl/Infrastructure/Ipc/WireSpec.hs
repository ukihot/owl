-- | Protocol Buffers の符号化の基本（設計書 9.9.3, NFR-SEC-014）。
module Owl.Infrastructure.Ipc.WireSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder, toLazyByteString, word8)
import Data.Word (Word64)
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , checkCoverage
    , choose
    , chooseInt
    , cover
    , elements
    , forAll
    , listOf
    , oneof
    , vectorOf
    , (===)
    )

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS

import Owl.Infrastructure.Ipc.Wire


run :: Builder -> ByteString
run = LBS.toStrict . toLazyByteString


spec :: Spec
spec = do
    describe "varint" $ do
        it "writes the protobuf varint and omits zero" $ do
            run (varint 1 0) `shouldBe` BS.empty
            run (varint 1 1) `shouldBe` BS.pack [0x08, 0x01]
            run (varint 1 300) `shouldBe` BS.pack [0x08, 0xac, 0x02]
            run (varint 2 maxBound) `shouldBe` BS.pack ([0x10] <> replicate 9 0xff <> [0x01])
        it "round-trips every value, including the largest" $
            mapM_
                (\n -> (decodeFields (run (varint 3 n)) >>= varintAt 3) `shouldBe` Just n)
                [1, 127, 128, 16383, 16384, 2 ^ (63 :: Int), maxBound :: Word64]
    describe "bytes and message" $ do
        it "writes the length before the bytes and omits empty bytes" $ do
            run (bytes 2 (BS.pack [1, 2, 3])) `shouldBe` BS.pack [0x12, 0x03, 1, 2, 3]
            run (bytes 2 BS.empty) `shouldBe` BS.empty
        it "writes an empty nested message, because being there is the value" $
            run (message 4 mempty) `shouldBe` BS.pack [0x22, 0x00]
    describe "decodeFields" $ do
        it "reads fields in order and defaults the missing ones" $ do
            let
                fields = decodeFields (BS.pack [0x08, 0x07, 0x12, 0x02, 0xaa, 0xbb])
            (fields >>= varintAt 1) `shouldBe` Just 7
            (fields >>= bytesAt 2) `shouldBe` Just (BS.pack [0xaa, 0xbb])
            (fields >>= varintAt 9) `shouldBe` Just 0
            (fields >>= bytesAt 9) `shouldBe` Just BS.empty
            (fields >>= messageAt 9) `shouldBe` Just Nothing
            (fields >>= messageAt 2) `shouldBe` Just (Just (BS.pack [0xaa, 0xbb]))
        it "takes the last of repeated scalar fields, as protobuf does" $
            (decodeFields (BS.pack [0x08, 0x01, 0x08, 0x02]) >>= varintAt 1) `shouldBe` Just 2
        it "skips fixed-width fields it does not know" $
            (decodeFields (BS.pack [0x0d, 1, 2, 3, 4, 0x11, 1, 2, 3, 4, 5, 6, 7, 8, 0x18, 0x05]) >>= varintAt 3)
                `shouldBe` Just 5
        it "picks the last member of a oneof" $
            (decodeFields (BS.pack [0x0a, 0x00, 0x12, 0x00]) >>= lastOf [1, 2])
                `shouldBe` Just (2, Bytes BS.empty)
        it "NFR-SEC-014 refuses a field of the wrong kind" $ do
            (decodeFields (BS.pack [0x08, 0x01]) >>= bytesAt 1) `shouldBe` Nothing
            (decodeFields (BS.pack [0x0a, 0x00]) >>= varintAt 1) `shouldBe` Nothing
        it "NFR-SEC-014 refuses truncated, overlong and invalid input" $
            mapM_
                (\input -> decodeFields (BS.pack input) `shouldBe` Nothing)
                [ [0x08] -- varint の値がない
                , [0x08, 0x80] -- varint が途中で終わる
                , [0x08] <> replicate 10 0xff <> [0x01] -- 10 バイトを超える varint
                , [0x08] <> replicate 9 0xff <> [0x02] -- 64 ビットを超える varint
                , [0x12, 0x05, 1, 2] -- 長さが入力を超える
                , [0x0b] -- group（種類 3）は扱わない
                , [0x0c] -- group の終わり（種類 4）
                , [0x0e] -- 種類 6
                , [0x00, 0x01] -- 欄の番号 0
                , [0x08, 0x80, 0x00] -- 最短でない varint（同じ値に二つの符号を許さない）
                , [0x88, 0x00, 0x01] -- 最短でない欄の番号
                , [0xf8, 0xff, 0xff, 0xff, 0x1f, 0x01] -- 欄の番号が 2^29 - 1 を超える
                , [0x0d, 1, 2] -- fixed32 が途中で終わる
                ]
        it "never crashes, and what it reads re-encodes to the same bytes" $
            checkCoverage $
                forAll (oneof [validFields, garbage]) \input ->
                    cover 30 (decodeFields input /= Nothing) "readable" $
                        cover 10 (decodeFields input == Nothing) "refused" $
                            maybe True ((== input) . run . foldMap reencode) (decodeFields input) === True


reencode :: (Int, Value) -> Builder
reencode = \case
    (n, VarInt v) -> key n 0 <> raw v
    (n, Bytes b) -> key n 2 <> raw (fromIntegral (BS.length b)) <> B.byteString b
    (n, Fixed b) -> key n (if BS.length b == 4 then 5 else 1) <> B.byteString b
    where
        key n t = raw (fromIntegral n * 8 + t)
        raw :: Word64 -> Builder
        raw v
            | v < 128 = word8 (fromIntegral v)
            | otherwise = word8 (fromIntegral (v `mod` 128) + 128) <> raw (v `div` 128)


-- | 正しく符号化された欄の列（varint は最短の形で書く）。
validFields :: Gen ByteString
validFields = run . mconcat <$> listOf field
    where
        field = do
            n <- chooseInt (1, 40)
            oneof
                [ varint n <$> choose (1, maxBound)
                , bytes n . BS.pack <$> (chooseInt (1, 4) >>= (`vectorOf` elements [0, 1, 255]))
                ]


garbage :: Gen ByteString
garbage =
    BS.pack
        <$> (chooseInt (1, 12) >>= (`vectorOf` elements [0x00, 0x08, 0x0a, 0x0b, 0x12, 0x80, 0xff, 0x05]))
