module Infrastructure.Store.BookKey
    ( currentDataKey
    , currentEvidenceKey
    , evidenceKeyAt
    , sealLocator
    , validLocator
    , openLocator
    )
where

import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Word (Word32)
import Text.Read (readMaybe)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Shared.Id (Id (..))
import Domain.Storage (SealedLocator (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Store.Object (currentKeyVersion)

import Infrastructure.Crypto qualified as Crypto


dataKeyAt :: OpenBook -> Word32 -> IO (Maybe ScrubbedBytes)
dataKeyAt b version = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repo) -> either (const Nothing) id <$> readKey (openedKeys b) repo (openedPeer b) (DataKey version)


currentDataKey :: OpenBook -> IO (Maybe (Word32, ScrubbedBytes))
currentDataKey b = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repo) ->
        currentKeyVersion (openedKeys b) repo (openedPeer b) >>= \case
            Left _ -> pure Nothing
            Right v -> fmap (v,) <$> dataKeyAt b v


-- | 所在には鍵の版を付ける。鍵の更新後も登録時の版で認証する。
sealLocator :: (Word32, ScrubbedBytes) -> ByteString -> IO (Maybe SealedLocator)
sealLocator (v, key) name =
    Crypto.seal key "owl/locator/1" name >>= \case
        Left _ -> pure Nothing
        Right (nonce, cipher) ->
            pure
                (Just (SealedLocator (T.show v <> "." <> TE.decodeUtf8 (convertToBase Base16 (nonce <> cipher)))))


-- | 復号した文字列をパスとして使わず、ID から導いた名前と一致する場合だけ読む。
validLocator :: OpenBook -> SealedLocator -> ByteString -> IO Bool
validLocator b locator expected = (== Just expected) <$> openLocator b locator


{- | 所在を復号する。走査で見つけた原本は正規名でない場所にあるため、
呼び出し側は相対パスとして厳しく確かめてから読むこと。
-}
openLocator :: OpenBook -> SealedLocator -> IO (Maybe ByteString)
openLocator b (SealedLocator value) = case T.splitOn "." value of
    [version, sealed]
        | Just v <- readMaybe (T.unpack version)
        , Right bytes <- convertFromBase Base16 (TE.encodeUtf8 sealed) -> do
            let
                (nonce, cipher) = BS.splitAt 24 bytes
            key <- dataKeyAt b v
            pure (key >>= \k -> either (const Nothing) Just (Crypto.open k nonce "owl/locator/1" cipher))
    _ -> pure Nothing


-- | 現在の EEK（原本の暗号化用、9.12.2）。版は DEK と同じ更新の数え方。
currentEvidenceKey :: OpenBook -> IO (Maybe (Word32, ScrubbedBytes))
currentEvidenceKey b = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repo) -> do
        version <- currentKeyVersion (openedKeys b) repo (openedPeer b)
        case version of
            Left _ -> pure Nothing
            Right v -> fmap (v,) <$> evidenceKeyAt b v


evidenceKeyAt :: OpenBook -> Word32 -> IO (Maybe ScrubbedBytes)
evidenceKeyAt b version = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repo) ->
        either (const Nothing) id
            <$> readKey (openedKeys b) repo (openedPeer b) (EvidenceKey version)
