-- | 保存先（Storage Provider, 設計書 6.21.1）。識別情報・対応する操作・保持機能を持つ値と実体。
module Owl.Domain.Storage.Provider
    ( StorageId
    , ProviderType (..)
    , StorageIdentity
    , mkStorageIdentity
    , storageIdentityText
    , StorageOperation (..)
    , RetentionFeatureKind (..)
    , FeatureCheck (..)
    , RetentionFeature (..)
    , StorageInput (..)
    , StorageProvider
    , registerStorage
    , storageId
    , storageInput
    , supportsAny
    )
where

import Data.Data (Data)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Set qualified as Set
import Data.Text qualified as T

import Owl.Domain.Shared.Id


type StorageId = Id 'KStorage


data ProviderType = LocalFilesystem | ExternalDisk | NetworkFilesystem | ObjectStorage | PeerHosted
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 保存先の識別情報（ボリュームの識別子・サーバーと共有名・エンドポイントとバケットなど）。
同じ保存先を同じものと判定するのに使う（ST6）。ドライブ文字・マウントポイント・認証情報を含めない（ST1）。
-}
newtype StorageIdentity = StorageIdentity Text
    deriving stock (Data, Eq, Generic, Ord, Show)


{- | 空でなく、認証情報らしいもの（URL の利用者情報・パスワード・秘密鍵・トークンなど）を含まない識別情報（ST1）。
認証情報の混入は推測でしか見分けられないので、疑わしいものを拒否する側に倒す。
-}
mkStorageIdentity :: Text -> Maybe StorageIdentity
mkStorageIdentity raw
    | T.null t = Nothing
    | any (`T.isInfixOf` lower) secrets = Nothing
    | hasUserInfo = Nothing
    | otherwise = Just (StorageIdentity t)
    where
        t = T.strip raw
        lower = T.toLower t
        secrets =
            [ "password"
            , "passwd"
            , "secret"
            , "token"
            , "apikey"
            , "api_key"
            , "access_key"
            , "accesskey"
            , "credential"
            , "private_key"
            ]
        hasUserInfo = case T.breakOn "://" t of
            (_, rest) | not (T.null rest) -> "@" `T.isInfixOf` T.takeWhile (/= '/') (T.drop 3 rest)
            _ -> False


storageIdentityText :: StorageIdentity -> Text
storageIdentityText (StorageIdentity t) = t


data StorageOperation
    = ListObjects
    | ReadObject
    | WriteObject
    | VerifyObject
    | DeleteObject
    | MoveObject
    | GetMetadata
    | CheckAvailability
    | CheckRetention
    | EnumerateCandidates
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data RetentionFeatureKind = ObjectLock | Versioning | WriteOnceMedia
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 保持機能を OWL が確認できたか（ST5：確認できなければ未確認として持つ）。
data FeatureCheck = ConfirmedAt UTCTime | Unconfirmed
    deriving stock (Data, Eq, Generic, Show)


data RetentionFeature = RetentionFeature RetentionFeatureKind FeatureCheck
    deriving stock (Data, Eq, Generic, Show)


data StorageInput = StorageInput
    { providerType :: ProviderType
    , identity :: StorageIdentity
    , capabilities :: Set StorageOperation
    , retentionFeatures :: [RetentionFeature]
    }
    deriving stock (Data, Eq, Generic, Show)


data StorageProvider = StorageProvider
    { storedStorageId :: StorageId
    , storedStorageInput :: StorageInput
    }
    deriving stock (Data, Eq, Generic, Show)


storageId :: StorageProvider -> StorageId
storageId = storedStorageId


storageInput :: StorageProvider -> StorageInput
storageInput = storedStorageInput


registerStorage :: StorageId -> StorageInput -> StorageProvider
registerStorage = StorageProvider


-- | 操作のどれか一つに対応する。空なら操作に依存しないので真。
supportsAny :: [StorageOperation] -> StorageProvider -> Bool
supportsAny ops p = null ops || any (`Set.member` capabilities (storageInput p)) ops
