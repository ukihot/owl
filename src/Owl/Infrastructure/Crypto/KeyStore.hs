{-# LANGUAGE ForeignFunctionInterface #-}

-- | 帳簿・端末・用途ごとの 256 bit 鍵を OS の資格情報ストアに置く（9.8.2）。
module Owl.Infrastructure.Crypto.KeyStore
    ( KeySlot (..)
    , KeyStoreError (..)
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


-- | 未登録とストア自体の失敗を区別する。読み出し先は消去可能なメモリに限る。
readKey :: UUID -> UUID -> KeySlot -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readKey repository peer slot = withCString (target repository peer slot) \name -> do
    (status, bytes) <- BA.allocRet 32 (nativeRead name)
    pure case status of
        1 -> Right (Just bytes)
        0 -> Right Nothing
        _ -> Left KeyStoreUnavailable


writeKey :: UUID -> UUID -> KeySlot -> ScrubbedBytes -> IO (Either KeyStoreError ())
writeKey repository peer slot bytes
    | BA.length bytes /= 32 = pure (Left InvalidKeySize)
    | otherwise = withCString (target repository peer slot) \name -> do
        status <- BA.withByteArray bytes (nativeWrite name)
        pure (if status == 1 then Right () else Left KeyStoreUnavailable)
