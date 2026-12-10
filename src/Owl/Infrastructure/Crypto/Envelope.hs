-- | 署名付きオブジェクトの Envelope（9.2.2）。署名者の信頼鍵は呼び出し側から受け取る。
module Owl.Infrastructure.Crypto.Envelope
    ( Header (..)
    , encryptObject
    , authenticateObject
    , inspectHeader
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.:), (.=))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as A
import Data.Aeson.Types qualified as A
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE

import Owl.Infrastructure.Crypto (open, seal, signBody, verifyBody)


data Header = Header {objectId :: UUID, repository :: UUID, keyVersion :: Word32}
    deriving stock (Eq, Show)


magic :: ByteString
magic = "OWLOBJ\n"


headerBytes :: Header -> ByteString
headerBytes h =
    LBS.toStrict
        ( encodeCanonical
            ( object
                [ "format" .= (2 :: Int)
                , "repository" .= repository h
                , "objectId" .= objectId h
                , "keyRef" .= object ["kind" .= ("DEK" :: Text), "version" .= keyVersion h]
                , "aead" .= ("xchacha20poly1305/1" :: Text)
                ]
            )
        )


inspectHeader :: ByteString -> Either String (Header, ByteString)
inspectHeader input = do
    rest <- maybe (Left "Envelope の magic が不正") Right (BS.stripPrefix magic input)
    let
        (raw, payload) = BS.break (== 10) rest
    when (BS.length raw > 1024 || BS.null payload) (Left "Envelope の見出しが不正")
    value <- A.eitherDecodeStrict raw
    header <-
        A.parseEither
            ( A.withObject "Envelope" \o -> do
                f <- o .: "format"
                aead <- o .: "aead"
                unless (f == (2 :: Int) && aead == ("xchacha20poly1305/1" :: Text)) (fail "未対応の Envelope または暗号方式")
                v <-
                    o .: "keyRef" >>= A.withObject "keyRef" \k -> do
                        kind <- k .: "kind"
                        unless (kind == ("DEK" :: Text)) (fail "未知の鍵の種類")
                        k .: "version"
                when (v == 0) (fail "鍵の版が不正")
                Header <$> o .: "objectId" <*> o .: "repository" <*> pure v
            )
            value
    unless (headerBytes header == raw) (Left "非正規の Envelope")
    pure (header, BS.drop 1 payload)


encryptObject
    :: Header -> ScrubbedBytes -> Ed.SecretKey -> Text -> Value -> IO (Either String ByteString)
encryptObject h dek secret kind body = case signed of
    Left e -> pure (Left e)
    Right bytes -> do
        let
            aad = magic <> headerBytes h <> "\n"
        fmap (\(nonce, ciphertext) -> aad <> nonce <> ciphertext) <$> seal dek aad bytes
    where
        signed = do
            when (keyVersion h == 0) (Left "鍵の版が不正")
            (peer, epoch) <- signer body
            sig <- signBody secret kind body
            let
                signature =
                    object
                        [ "alg" .= ("ed25519/1" :: Text)
                        , "peer" .= peer
                        , "epoch" .= epoch
                        , "value" .= TE.decodeUtf8 (convertToBase Base16 sig)
                        ]
            pure
                (LBS.toStrict (encodeCanonical (object ["kind" .= kind, "body" .= body, "signature" .= signature])))


signer :: Value -> Either String (UUID, Word32)
signer =
    A.parseEither
        ( A.withObject "signed body" \o -> do
            peer <- o .: "peer"
            epoch <- o .: "epoch"
            when (epoch == 0) (fail "Epoch が不正")
            pure (peer, epoch)
        )


authenticateObject
    :: UUID
    -> Maybe UUID
    -> ScrubbedBytes
    -> ByteString
    -> Either String (UUID, Word32, Ed.PublicKey -> Either String (Text, Value))
authenticateObject repo expected dek input = do
    (h, payload) <- inspectHeader input
    unless (repo == repository h && all (== objectId h) expected) (Left "帳簿またはオブジェクトの ID が違う")
    let
        (nonce, sealed) = BS.splitAt 24 payload
    bytes <- open dek nonce (magic <> headerBytes h <> "\n") sealed
    value <- A.eitherDecodeStrict bytes
    (kind, body, signature) <-
        A.parseEither
            ( A.withObject "signed object" \o ->
                (,,) <$> o .: "kind" <*> o .: "body" <*> o .: "signature"
            )
            value
    (peer, epoch) <- signer body
    (alg, sigPeer, sigEpoch, encoded) <-
        A.parseEither
            ( A.withObject "signature" \o ->
                (,,,) <$> o .: "alg" <*> o .: "peer" <*> o .: "epoch" <*> o .: "value"
            )
            signature
    unless (alg == ("ed25519/1" :: Text) && sigPeer == peer && sigEpoch == epoch) (Left "署名者または署名方式が不正")
    sig <- convertFromBase Base16 (TE.encodeUtf8 encoded)
    pure
        ( peer
        , epoch
        , \public -> do
            verifyBody public kind body sig
            unless (LBS.toStrict (encodeCanonical value) == bytes) (Left "非正規の署名データ")
            pure (kind, body)
        )
