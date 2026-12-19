{-# LANGUAGE ForeignFunctionInterface #-}

{- | 帳簿・端末・用途ごとの 256 bit 鍵の置き場（9.8.2）。実際の置き場は OS の資格情報ストア（'osKeyStore'）。
置き場は関数のレコードで渡す（実装が二つある：OS のストアと、ホストを汚さないテスト用のメモリ上の置き場）。
鍵の大きさの検査と名前の付け方は置き場によらずここで行う。
-}
module Infrastructure.Crypto.KeyStore
    ( KeyStore (..)
    , KeySlot (..)
    , KeyStoreError (..)
    , osKeyStore
    , readKey
    , writeKey
    , readCredential
    , writeCredential
    , maxCredentialBytes
    )
where

import Data.ByteArray (ScrubbedBytes)
import Data.List (isInfixOf)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)

import Data.ByteArray qualified as BA
import Data.UUID.Types qualified as UUID


data KeySlot
    = RootKey
    | SigningKey
    | ExchangeKey
    | DataKey Word32
    | EvidenceKey Word32
    | TrustedSigner UUID Word32
    deriving stock (Eq, Show)


data KeyStoreError = KeyStoreUnavailable | InvalidKeySize
    deriving stock (Eq, Show)


target :: UUID -> UUID -> KeySlot -> String
target repository peer slot =
    "owl/1/" <> UUID.toString repository <> "/" <> UUID.toString peer <> "/" <> case slot of
        RootKey -> "root"
        SigningKey -> "sign"
        ExchangeKey -> "exchange"
        DataKey n -> "dek/" <> show n
        EvidenceKey n -> "eek/" <> show n
        TrustedSigner author epoch -> "trusted/" <> UUID.toString author <> "/" <> show epoch


foreign import ccall safe "owl_secret_read"
    nativeRead :: CString -> Ptr Word8 -> CInt -> Ptr CInt -> IO CInt


foreign import ccall safe "owl_secret_write" nativeWrite :: CString -> Ptr Word8 -> CInt -> IO CInt


-- | 保存先の認証情報の上限（バイト）。OS の資格情報ストアの上限より十分小さい。
maxCredentialBytes :: Int
maxCredentialBytes = 4096


-- | 鍵の置き場：名前（'target'）ごとに 32 バイトの値を読み書きする。未登録は @Right Nothing@。
data KeyStore = KeyStore {
    fetchSecret :: String -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
    , storeSecret :: String -> ScrubbedBytes -> IO (Either KeyStoreError ())
    }


-- | OS の資格情報ストア（Windows の資格情報マネージャー・macOS のキーチェーン・Secret Service）。
osKeyStore :: KeyStore
osKeyStore =
    KeyStore {
        fetchSecret = \name -> withCString name \c -> alloca \lenPtr -> do
            ((status, len), bytes) <-
                BA.allocRet maxCredentialBytes \buffer -> do
                    status <- nativeRead c buffer (fromIntegral maxCredentialBytes) lenPtr
                    len <- peek lenPtr
                    pure (status, fromIntegral len)
            pure case status of
                1
                    | len >= 0 && len <= maxCredentialBytes ->
                        Right (Just (BA.take len bytes))
                0 -> Right Nothing
                _ -> Left KeyStoreUnavailable
        , storeSecret = \name bytes -> withCString name \c -> do
            status <-
                BA.withByteArray bytes \buffer ->
                    nativeWrite c buffer (fromIntegral (BA.length bytes))
            pure (if status == 1 then Right () else Left KeyStoreUnavailable)
        }


-- | 未登録とストア自体の失敗を区別する。読み出し先は消去可能なメモリに限る。
readKey :: KeyStore -> UUID -> UUID -> KeySlot -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readKey keys repository peer slot =
    fetchSecret keys (target repository peer slot) >>= \case
        Right (Just bytes) | BA.length bytes /= 32 -> pure (Left InvalidKeySize)
        result -> pure result


writeKey :: KeyStore -> UUID -> UUID -> KeySlot -> ScrubbedBytes -> IO (Either KeyStoreError ())
writeKey keys repository peer slot bytes
    | BA.length bytes /= 32 = pure (Left InvalidKeySize)
    | otherwise = storeSecret keys (target repository peer slot) bytes


{- | 保存先の認証情報（FR-STG-007）。鍵と同じ OS の資格情報ストアに、鍵とは別の名前で置く。
会計記録・Manifest・同期・ログ・平文の設定には書かない。端末間で共有しない
（名前は帳簿と端末を含む）。名前は小文字・数字・@/@・@-@ だけを受け付ける。
-}
readCredential
    :: KeyStore -> UUID -> UUID -> String -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readCredential keys repository peer label
    | validLabel label =
        fetchSecret keys (credentialTarget repository peer label) >>= \case
            Right (Just bytes)
                | BA.length bytes < 1 || BA.length bytes > maxCredentialBytes ->
                    pure (Left InvalidKeySize)
            result -> pure result
    | otherwise = pure (Left InvalidKeySize)


writeCredential
    :: KeyStore -> UUID -> UUID -> String -> ScrubbedBytes -> IO (Either KeyStoreError ())
writeCredential keys repository peer label bytes
    | validLabel label
    , BA.length bytes >= 1 && BA.length bytes <= maxCredentialBytes =
        storeSecret keys (credentialTarget repository peer label) bytes
    | otherwise = pure (Left InvalidKeySize)


credentialTarget :: UUID -> UUID -> String -> String
credentialTarget repository peer label =
    "owl/1/" <> UUID.toString repository <> "/" <> UUID.toString peer <> "/credential/" <> label


validLabel :: String -> Bool
validLabel label =
    not (null label)
        && length label <= 128
        && all (`elem` ("abcdefghijklmnopqrstuvwxyz0123456789/-" :: String)) label
        && take 1 label /= "/"
        && drop (length label - 1) label /= "/"
        && not ("//" `isInfixOf` label)
