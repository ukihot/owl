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
    )
where

import Data.ByteArray (ScrubbedBytes)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)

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


foreign import ccall safe "owl_key_read" nativeRead :: CString -> Ptr Word8 -> IO CInt


foreign import ccall safe "owl_key_write" nativeWrite :: CString -> Ptr Word8 -> IO CInt


-- | 鍵の置き場：名前（'target'）ごとに 32 バイトの値を読み書きする。未登録は @Right Nothing@。
data KeyStore = KeyStore
    { fetchSecret :: String -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
    , storeSecret :: String -> ScrubbedBytes -> IO (Either KeyStoreError ())
    }


-- | OS の資格情報ストア（Windows の資格情報マネージャー・macOS のキーチェーン・Secret Service）。
osKeyStore :: KeyStore
osKeyStore =
    KeyStore
        { fetchSecret = \name -> withCString name \c -> do
            (status, bytes) <- BA.allocRet 32 (nativeRead c)
            pure case status of
                1 -> Right (Just bytes)
                0 -> Right Nothing
                _ -> Left KeyStoreUnavailable
        , storeSecret = \name bytes -> withCString name \c -> do
            status <- BA.withByteArray bytes (nativeWrite c)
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
