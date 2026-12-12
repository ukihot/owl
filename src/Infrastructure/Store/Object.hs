-- | オブジェクトの配置と署名・暗号化した Envelope（9.2）。
module Infrastructure.Store.Object
    ( objectPath
    , objectFiles
    , encodeObject
    , decodeObject
    , currentKeyVersion
    )
where

import Control.Monad (filterM)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, takeFileName, (</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Store.Layout (objectsDir)

import Infrastructure.Crypto.Envelope qualified as Envelope


-- | @store/objects/<先頭2文字>/<object-id>.owl@
objectPath :: FilePath -> UUID -> FilePath
objectPath root objectId = objectsDir root </> take 2 name </> (name <> ".owl")
    where
        name = UUID.toString objectId


{- | 保存されているオブジェクトのファイル（ID の順。順序の根拠には使わない）。
名前が ID でない @.owl@ ファイルは 'Nothing' で返す（壊れたものとして報告する）。
-}
objectFiles :: FilePath -> IO [(Maybe UUID, FilePath)]
objectFiles root = do
    exists <- doesDirectoryExist (objectsDir root)
    if not exists
        then pure []
        else do
            shards <- map (objectsDir root </>) <$> listDirectory (objectsDir root)
            dirs <- filterM doesDirectoryExist shards
            files <- concat <$> traverse (\d -> map (d </>) <$> listDirectory d) dirs
            owl <- filterM doesFileExist [f | f <- files, takeExtension f == ".owl"]
            pure [(UUID.fromString (dropExtension (takeFileName f)), f) | f <- owl]


{- | この端末が持つ DEK の最新版。版は 1 から欠けなく登録されている前提で、登録の有無を順に確かめる。
鍵の更新（9.8.4）の後は新しい版が返り、以後のオブジェクトはその版で暗号化される。古い版も残るので
古いオブジェクトはそのまま読める。
-}
currentKeyVersion :: KeyStore -> UUID -> UUID -> IO (Either String Word32)
currentKeyVersion keys repository peer = go 1
    where
        go v
            | v > 10000 = pure (Left "鍵の版が多すぎる")
            | otherwise =
                readKey keys repository peer (DataKey v) >>= \case
                    Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
                    Right Nothing
                        | v == 1 -> pure (Left "帳簿の鍵がこの端末に登録されていない")
                        | otherwise -> pure (Right (v - 1))
                    Right (Just _) -> go (v + 1)


-- | 鍵の不足や認証の失敗を保存前に返す。暗号化には DEK の最新版を使う。
encodeObject
    :: KeyStore -> UUID -> UUID -> BookId -> Text -> Value -> IO (Either String LBS.ByteString)
encodeObject keys peer objectId (Id repository) kind body = do
    version <- currentKeyVersion keys repository peer
    case version of
        Left e -> pure (Left e)
        Right v -> do
            dek <- required keys repository peer (DataKey v)
            signing <- required keys repository peer SigningKey
            case (,) <$> dek <*> signing of
                Left e -> pure (Left e)
                Right (key, seed) -> case Ed.secretKey seed of
                    CryptoFailed _ -> pure (Left "署名鍵が不正")
                    CryptoPassed secret ->
                        fmap LBS.fromStrict
                            <$> Envelope.encryptObject
                                (Envelope.Header objectId repository v)
                                key
                                secret
                                kind
                                body


decodeObject
    :: KeyStore -> UUID -> BookId -> Maybe UUID -> ByteString -> IO (Either String (Text, Value))
decodeObject keys peer (Id repository) expected bytes = case Envelope.inspectHeader bytes of
    Left e -> pure (Left e)
    Right (header, _)
        | Envelope.repository header /= repository || any (/= Envelope.objectId header) expected ->
            pure (Left "帳簿またはオブジェクトの ID が違う")
        | otherwise -> do
            dek <- required keys repository peer (DataKey (Envelope.keyVersion header))
            case dek >>= (\k -> Envelope.authenticateObject repository expected k bytes) of
                Left e -> pure (Left e)
                Right (author, epoch, verify) -> do
                    pinned <- required keys repository peer (TrustedSigner author epoch)
                    pure do
                        key <- pinned
                        case Ed.publicKey key of
                            CryptoFailed _ -> Left "登録された公開鍵が不正"
                            CryptoPassed public -> verify public


required :: KeyStore -> UUID -> UUID -> KeySlot -> IO (Either String ScrubbedBytes)
required keys repository peer slot =
    readKey keys repository peer slot >>= \case
        Left _ -> pure (Left "E-CRY-001 KeyStoreUnavailable")
        Right Nothing -> pure (Left "帳簿の鍵がこの端末に登録されていない")
        Right (Just key) -> pure (Right key)
