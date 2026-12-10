-- | 保存オブジェクトの本文に対する署名と認証付き暗号（設計書 9.2・9.8）。
module Owl.Infrastructure.Crypto
    ( seal
    , sealBytes
    , open
    , openBytes
    , signBody
    , verifyBody
    , WrappedKey (..)
    , KeyPurpose (..)
    , WrapTarget (..)
    , wrapKey
    , unwrapKey
    , deriveRecoveryKey
    )
where

import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value (..))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Crypto.Cipher.ChaChaPoly1305 qualified as Cipher
import Crypto.Hash qualified as Hash
import Crypto.KDF.Argon2 qualified as Argon2
import Crypto.KDF.HKDF qualified as HKDF
import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID


checked :: CryptoFailable a -> Either String a
checked (CryptoPassed x) = Right x
checked (CryptoFailed _) = Left "鍵・nonce・署名の形式が不正"


-- | nonce は暗号化のたびに生成する。暗号文の末尾は 16 バイトの認証タグ。
seal :: ScrubbedBytes -> ByteString -> ByteString -> IO (Either String (ByteString, ByteString))
seal = sealBytes


sealBytes
    :: BA.ByteArray a => ScrubbedBytes -> ByteString -> a -> IO (Either String (ByteString, ByteString))
sealBytes secret aad plaintext = do
    nonce <- getRandomBytes 24
    pure do
        state <- initial secret nonce aad
        let
            (ciphertext, end) = Cipher.encrypt plaintext state
        pure (nonce, BA.convert ciphertext <> BA.convert (Cipher.finalize end))


open :: ScrubbedBytes -> ByteString -> ByteString -> ByteString -> Either String ByteString
open = openBytes


openBytes
    :: BA.ByteArray a => ScrubbedBytes -> ByteString -> ByteString -> ByteString -> Either String a
openBytes secret nonce aad sealed = do
    state <- initial secret nonce aad
    let
        (ciphertext, tag) = BS.splitAt (BS.length sealed - 16) sealed
        (plaintext, end) = Cipher.decrypt (BA.convert ciphertext) state
    if BA.constEq tag (Cipher.finalize end)
        then Right plaintext
        else Left "暗号文の認証に失敗"


initial :: ScrubbedBytes -> ByteString -> ByteString -> Either String Cipher.State
initial secret nonce aad = do
    key <- checked (Cipher.key secret)
    iv <- checked (Cipher.nonce24 nonce)
    pure (Cipher.finalizeAAD (Cipher.appendAAD aad (Cipher.initializeX key iv)))


signBody :: Ed.SecretKey -> Text -> Value -> Either String ByteString
signBody key kind body = BA.convert . Ed.sign key (Ed.toPublic key) <$> signatureInput kind body


verifyBody :: Ed.PublicKey -> Text -> Value -> ByteString -> Either String ()
verifyBody key kind body bytes = do
    signature <- checked (Ed.signature bytes)
    input <- signatureInput kind body
    if Ed.verify key input signature then Right () else Left "本文の署名が一致しない"


signatureInput :: Text -> Value -> Either String ByteString
signatureInput kind body = do
    validNumbers body
    pure ("owl/sig/1/" <> TE.encodeUtf8 kind <> LBS.toStrict (encodeCanonical body))
    where
        validNumbers (Object fields) = traverse_ validNumbers fields
        validNumbers (Array values) = traverse_ validNumbers values
        validNumbers (Number n)
            | abs n > 9007199254740991 || fromInteger (truncate n) /= n = Left "JSON 数値は安全な整数に限る"
        validNumbers _ = Right ()


data KeyPurpose = DEK | EEK deriving stock (Eq, Show)


data WrapTarget = WrapTarget UUID KeyPurpose Word32 UUID deriving stock (Eq, Show)


data WrappedKey = WrappedKey X25519.PublicKey ByteString ByteString deriving stock Eq


-- | 各フィールドの位置と長さは固定。整数はネットワークバイト順。
wrapInfo :: WrapTarget -> ByteString
wrapInfo (WrapTarget repo purpose version recipient) =
    BS.concat ["owl/key-wrap/1", uuid repo, label, encodedVersion, uuid recipient]
    where
        uuid = LBS.toStrict . UUID.toByteString
        encodedVersion = LBS.toStrict (Builder.toLazyByteString (Builder.word32BE version))
        label = case purpose of DEK -> "DEK"; EEK -> "EEK"


wrappingKey :: X25519.PublicKey -> X25519.SecretKey -> ByteString -> Either String ScrubbedBytes
wrappingKey public private info =
    let
        shared = X25519.dh public private
    in
        if BA.constEq shared (BS.replicate 32 0)
            then Left "鍵交換の公開鍵が不正"
            else Right (HKDF.expand (HKDF.extract BS.empty shared :: HKDF.PRK Hash.SHA256) info 32)


-- | 受取人ごとに使い捨ての鍵交換鍵を作る。包装する平文は ScrubbedBytes に保つ。
wrapKey :: X25519.PublicKey -> WrapTarget -> ScrubbedBytes -> IO (Either String WrappedKey)
wrapKey recipient target raw
    | BA.length raw /= 32 = pure (Left "包装する鍵の長さが不正")
    | otherwise = do
        ephemeral <- X25519.generateSecretKey
        let
            info = wrapInfo target
        case wrappingKey recipient ephemeral info of
            Left e -> pure (Left e)
            Right key -> fmap (uncurry (WrappedKey (X25519.toPublic ephemeral))) <$> sealBytes key info raw


unwrapKey :: X25519.SecretKey -> WrapTarget -> WrappedKey -> Either String ScrubbedBytes
unwrapKey private target (WrappedKey ephemeral nonce ciphertext)
    | BS.length ciphertext /= 48 = Left "包装された鍵の長さが不正"
    | otherwise = do
        let
            info = wrapInfo target
        key <- wrappingKey ephemeral private info
        openBytes key nonce info ciphertext


-- | argon2id/1 の固定パラメータ。復旧パッケージごとに 16 バイトの salt を生成する。
deriveRecoveryKey :: ScrubbedBytes -> ByteString -> Either String ScrubbedBytes
deriveRecoveryKey code salt
    | BA.length code == 0 || BS.length salt /= 16 = Left "復旧コードまたは salt の形式が不正"
    | otherwise = checked (Argon2.hash options code salt 32)
    where
        options = Argon2.Options 3 65536 4 Argon2.Argon2id Argon2.Version13
