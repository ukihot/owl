{- | 端末ごとの保存先の接続設定（設計書 9.12.1、Phase 13 T13-02）。

保存先の識別情報（ハッシュ）だけが正本に記録される。接続先（NAS のマウント先、
S3 のエンドポイント・バケット等）は端末ごとに違うので、帳簿のローカル状態
（@.owl\/state\/storage-providers.json@、同期しない）に置く。
認証情報はここに書かない（OS の資格情報ストア。FR-STG-007）。
壊れた設定は空として扱わず、失敗として返す（保存先が消えたように見せない）。
-}
module Infrastructure.Storage.Registry
    ( ProviderConfig (..)
    , providerConfigPath
    , loadProviderConfigs
    , saveProviderConfig
    )
where

import Control.Exception (IOException, try)
import Data.Aeson (Value (..), decodeStrict, encode, object, (.=))
import Data.Aeson.Types (parseMaybe, withObject, (.:), (.:?))
import Data.Map.Strict (Map)
import Data.Text (Text)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map

import Infrastructure.Storage.Local (StorageError (..), storageIO)
import Infrastructure.Storage.Nas (NasProtocol (..))
import Infrastructure.Storage.S3 (S3Config, mkS3Config, s3Bucket, s3Endpoint, s3Prefix, s3Region)
import Infrastructure.Store.Layout (stateDir, writeDurably)

import Domain.Storage qualified as S


-- | 端末ごとの接続設定。認証情報を含めない。
data ProviderConfig
    = NasProviderConfig NasProtocol Text Text FilePath
    | S3ProviderConfig S3Config
    deriving stock (Eq, Show)


providerConfigPath :: FilePath -> FilePath
providerConfigPath root = stateDir root </> "storage-providers.json"


loadProviderConfigs :: FilePath -> IO (Either StorageError (Map Text ProviderConfig))
loadProviderConfigs root = do
    let
        path = providerConfigPath root
    exists <- doesFileExist path
    if not exists
        then pure (Right Map.empty)
        else do
            outcome <- try @IOException (BS.readFile path)
            pure case outcome of
                Left _ -> Left ProviderFailure
                Right bytes -> maybe (Left ProviderFailure) Right (decodeConfigs bytes)


saveProviderConfig
    :: FilePath -> S.StorageIdentity -> ProviderConfig -> IO (Either StorageError ())
saveProviderConfig root identity config = do
    loaded <- loadProviderConfigs root
    case loaded of
        Left problem -> pure (Left problem)
        Right configs -> do
            let
                updated = Map.insert (S.storageIdentityText identity) config configs
            storageIO do
                createDirectoryIfMissing True (stateDir root)
                writeDurably root True (providerConfigPath root) (encodeConfigs updated)


encodeConfigs :: Map Text ProviderConfig -> LBS.ByteString
encodeConfigs configs =
    encode
        ( object
            [ "version" .= (1 :: Int)
            , "providers"
                .= object
                    [ Key.fromText identity .= encodeConfig config
                    | (identity, config) <- Map.toList configs
                    ]
            ]
        )
    where
        encodeConfig = \case
            NasProviderConfig protocol server share mount ->
                object
                    [ "type" .= ("nas" :: Text)
                    , "protocol" .= protocolName protocol
                    , "server" .= server
                    , "share" .= share
                    , "mount" .= mount
                    ]
            S3ProviderConfig config ->
                object
                    [ "type" .= ("s3" :: Text)
                    , "endpoint" .= s3Endpoint config
                    , "region" .= s3Region config
                    , "bucket" .= s3Bucket config
                    , "prefix" .= s3Prefix config
                    ]
        protocolName = \case
            Smb -> "smb" :: Text
            Nfs -> "nfs"


decodeConfigs :: BS.ByteString -> Maybe (Map Text ProviderConfig)
decodeConfigs bytes = do
    value <- decodeStrict bytes
    providers <- parseMaybe parser value
    traverse decodeConfig providers
    where
        parser = withObject "providers" \object' -> do
            version <- object' .: "version"
            if version /= (1 :: Int)
                then fail "version"
                else do
                    Object fields <- object' .: "providers"
                    pure
                        ( Map.fromList
                            [(Key.toText key, field) | (key, field) <- KeyMap.toList fields]
                        )
        decodeConfig = parseMaybe $
            withObject "provider" \object' -> do
                kind <- object' .: "type"
                case (kind :: Text) of
                    "nas" -> do
                        protocolText <- object' .: "protocol"
                        protocol <- case protocolText :: Text of
                            "smb" -> pure Smb
                            "nfs" -> pure Nfs
                            _ -> fail "protocol"
                        NasProviderConfig protocol
                            <$> object' .: "server"
                            <*> object' .: "share"
                            <*> object' .: "mount"
                    "s3" -> do
                        endpoint <- object' .: "endpoint"
                        region <- object' .: "region"
                        bucket <- object' .: "bucket"
                        prefix <- object' .:? "prefix"
                        case mkS3Config endpoint region bucket (maybe "" id prefix) of
                            Right config -> pure (S3ProviderConfig config)
                            Left _ -> fail "s3 config"
                    _ -> fail "type"
