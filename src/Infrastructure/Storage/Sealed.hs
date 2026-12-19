{- | 暗号化を求める保存先（S3 互換等）に置く原本（設計書 9.12.2、Phase 13）。

原本ごとに使い捨ての鍵を作り、EEK で包装して暗号文と一緒に置く。
形式：@OWLSEAL1@ + EEK の版（4 バイト）+ 包装の nonce（24）+ 包装した鍵（48）
+ nonce（24）+ 暗号文。証憑と原本の ID を AAD に含めるので、
別の証憑の場所へ移し替えても開けない。平文は保存先に置かない。
-}
module Infrastructure.Storage.Sealed
    ( sealOriginal
    , openOriginal
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Word (Word32)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Evidence (ArtifactId, EvidenceId)
import Domain.Shared.Id (Id (..))

import Infrastructure.Crypto qualified as Crypto


magic :: ByteString
magic = "OWLSEAL1"


aad :: EvidenceId -> ArtifactId -> ByteString
aad (Id evidence) (Id artifact) =
    TE.encodeUtf8
        ("owl/sealed-original/1" <> UUID.toText evidence <> ":" <> UUID.toText artifact)


sealOriginal
    :: (Word32, ScrubbedBytes)
    -- ^ 現在の EEK（版と鍵）
    -> EvidenceId
    -> ArtifactId
    -> ByteString
    -> IO (Maybe ByteString)
sealOriginal (version, eek) evidence artifact plaintext = do
    objectKey <- getRandomBytes 32 :: IO ScrubbedBytes
    wrapped <- Crypto.seal eek (aad evidence artifact) (BA.convert objectKey :: ByteString)
    sealed <- Crypto.seal objectKey (aad evidence artifact) plaintext
    pure case (wrapped, sealed) of
        (Right (wrapNonce, wrappedKey), Right (nonce, ciphertext)) ->
            Just
                ( magic
                    <> word32Bytes version
                    <> wrapNonce
                    <> wrappedKey
                    <> nonce
                    <> ciphertext
                )
        _ -> Nothing


openOriginal
    :: (Word32 -> IO (Maybe ScrubbedBytes))
    -- ^ 版ごとの EEK
    -> EvidenceId
    -> ArtifactId
    -> ByteString
    -> IO (Maybe ByteString)
openOriginal eekAt evidence artifact bytes
    | BS.length bytes < headerLength + 16 = pure Nothing
    | BS.take 8 bytes /= magic = pure Nothing
    | otherwise = do
        let
            version = bytesWord32 (BS.take 4 (BS.drop 8 bytes))
            wrapNonce = BS.take 24 (BS.drop 12 bytes)
            wrappedKey = BS.take 48 (BS.drop 36 bytes)
            nonce = BS.take 24 (BS.drop 84 bytes)
            ciphertext = BS.drop headerLength bytes
        eek <- eekAt version
        pure do
            key <- eek
            objectKey <-
                either
                    (const Nothing)
                    Just
                    (Crypto.open key wrapNonce (aad evidence artifact) wrappedKey)
            either
                (const Nothing)
                Just
                (Crypto.open (BA.convert objectKey) nonce (aad evidence artifact) ciphertext)
    where
        headerLength = 8 + 4 + 24 + 48 + 24


word32Bytes :: Word32 -> ByteString
word32Bytes value =
    BS.pack
        [ fromIntegral (value `div` 16777216)
        , fromIntegral (value `div` 65536)
        , fromIntegral (value `div` 256)
        , fromIntegral value
        ]


bytesWord32 :: ByteString -> Word32
bytesWord32 = BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0
