{- | Protocol Buffers の符号化の基本（varint・長さ付きの値）。IPC（設計書 9.9.3）の型付きのメッセージが使う。

読み取りは信頼できない入力を前提にする：長さ・欄の番号・符号化の種類が定義に合わなければ 'Nothing'。
同じ値に二つの符号を許さないよう、最短でない varint も拒否する（Rust の prost は最短の形だけを書く）。
-}
module Owl.Infrastructure.Ipc.Wire
    ( Value (..)
    , Fields
    , decodeFields
    , varint
    , bytes
    , message
    , varintAt
    , bytesAt
    , messageAt
    , lastOf
    )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.Maybe (fromMaybe)
import Data.Word (Word64)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B


-- | 欄の値。固定長（fixed32・fixed64）は読み飛ばせるように持つ。
data Value
    = VarInt Word64
    | Bytes ByteString
    | Fixed ByteString
    deriving stock (Eq, Show)


-- | 欄の番号と値（現れた順）。
type Fields = [(Int, Value)]


-- | 欄の番号の上限（protobuf の定義）。
maxField :: Word64
maxField = 2 ^ (29 :: Int) - 1


decodeFields :: ByteString -> Maybe Fields
decodeFields input
    | BS.null input = Just []
    | otherwise = do
        (tag, afterKey) <- readVarint input
        let
            n = tag `shiftR` 3
        if n == 0 || n > maxField
            then Nothing
            else do
                (value, rest) <- case tag .&. 7 of
                    0 -> (\(v, r) -> (VarInt v, r)) <$> readVarint afterKey
                    1 -> fixed 8 afterKey
                    2 -> do
                        (len, afterLen) <- readVarint afterKey
                        if len > fromIntegral (BS.length afterLen)
                            then Nothing
                            else
                                let
                                    (b, r) = BS.splitAt (fromIntegral len) afterLen
                                in
                                    Just (Bytes b, r)
                    5 -> fixed 4 afterKey
                    _ -> Nothing
                ((fromIntegral n, value) :) <$> decodeFields rest
    where
        fixed width b
            | BS.length b < width = Nothing
            | otherwise = let (v, r) = BS.splitAt width b in Just (Fixed v, r)


-- | 最短の形の varint を読む（最大 10 バイト・64 ビット以内）。
readVarint :: ByteString -> Maybe (Word64, ByteString)
readVarint = go 0 0
    where
        go :: Int -> Word64 -> ByteString -> Maybe (Word64, ByteString)
        go i acc b =
            BS.uncons b >>= \(byte, rest) -> step i (acc .|. (fromIntegral (byte .&. 0x7f) `shiftL` (7 * i))) byte rest
        step i acc byte rest
            | i == 9 && byte > 1 = Nothing
            | byte == 0 && i > 0 = Nothing
            | byte < 0x80 = Just (acc, rest)
            | otherwise = go (i + 1) acc rest


writeVarint :: Word64 -> Builder
writeVarint v
    | v < 0x80 = B.word8 (fromIntegral v)
    | otherwise = B.word8 (fromIntegral (v .&. 0x7f) .|. 0x80) <> writeVarint (v `shiftR` 7)


key :: Int -> Word64 -> Builder
key n wireType = writeVarint (fromIntegral n `shiftL` 3 .|. wireType)


-- | varint の欄。値が 0 なら書かない（proto3 の既定値）。
varint :: Int -> Word64 -> Builder
varint _ 0 = mempty
varint n v = key n 0 <> writeVarint v


-- | 長さ付きの欄。空なら書かない。
bytes :: Int -> ByteString -> Builder
bytes n b
    | BS.null b = mempty
    | otherwise = message n (B.byteString b)


-- | 入れ子のメッセージの欄。空でも書く（あることに意味がある）。
message :: Int -> Builder -> Builder
message n body = key n 2 <> writeVarint (fromIntegral (BS.length strict)) <> B.byteString strict
    where
        strict = BS.toStrict (B.toLazyByteString body)


-- | 欄の値（なければ既定値 0）。種類が違えば 'Nothing'。
varintAt :: Int -> Fields -> Maybe Word64
varintAt n fields = case lastAt n fields of
    Nothing -> Just 0
    Just (VarInt v) -> Just v
    Just _ -> Nothing


-- | 欄の値（なければ空）。種類が違えば 'Nothing'。
bytesAt :: Int -> Fields -> Maybe ByteString
bytesAt n fields = fromMaybe BS.empty <$> messageAt n fields


-- | 入れ子のメッセージ（なければ @Just Nothing@）。種類が違えば 'Nothing'。
messageAt :: Int -> Fields -> Maybe (Maybe ByteString)
messageAt n fields = case lastAt n fields of
    Nothing -> Just Nothing
    Just (Bytes b) -> Just (Just b)
    Just _ -> Nothing


-- | 候補の番号のうち、最後に現れた欄（oneof）。
lastOf :: [Int] -> Fields -> Maybe (Int, Value)
lastOf ns fields = case reverse (filter ((`elem` ns) . fst) fields) of
    [] -> Nothing
    found : _ -> Just found


lastAt :: Int -> Fields -> Maybe Value
lastAt n fields = snd <$> lastOf [n] fields
