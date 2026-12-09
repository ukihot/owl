{- | 原本の所在（Storage Location）と検証（Evidence Verification）（設計書 6.21.2〜6.21.3）。

所在の状態は観測した時刻と組で持ち、最も新しい観測で決まる（ST4）。過去の確認を現在の状態として扱わない。
-}
module Owl.Domain.Storage.Location
    ( LocationId
    , VerificationId
    , SealedLocator (..)
    , LocationInput (..)
    , Availability (..)
    , Observation (..)
    , ObservationSource (..)
    , VerificationKind (..)
    , requiredOperations
    , FailureReason (..)
    , VerificationResult (..)
    , Verification (..)
    , isPerformed
    , hashConsistent
    , LocationStatus (..)
    , StorageLocation
    , locationId
    , locationInput
    , locationStatus
    , locationObservations
    , locationVerifications
    , isActiveLocation
    , currentObservation
    , lastVerifiedAt
    , registerLocation
    , addVerification
    , addObservation
    , removeLocation
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.ContentHash (ContentHash)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Storage.Provider (StorageId, StorageOperation (..))


type LocationId = Id 'KLocation


type VerificationId = Id 'KVerification


{- | 保存先の中の位置（パス・オブジェクトのキー）を暗号化したもの。平文の位置を会計記録に含めない（FR-STG-002）。
暗号化と復号は Infrastructure が行い、ドメインは中身を解釈しない。
-}
newtype SealedLocator = SealedLocator Text
    deriving stock (Data, Eq, Generic, Show)


data LocationInput = LocationInput
    { locationEvidence :: Id 'KEvidence
    , locationArtifact :: Id 'KArtifact
    , locationStorage :: StorageId
    , locationLocator :: SealedLocator
    , locationCustodian :: Text
    -- ^ 保管者（申告）
    , locationPriority :: Int
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 所在の状態（FR-STG-003）。申告（'Claimed'）と確認（'Verified'）、未接続（'Offline'）と不在（'Missing'）を区別する。
data Availability = Claimed | Verified | Online | Offline | Unreachable | Missing | Corrupted | Unknown
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data ObservationSource = Registration | DirectObservation | FromVerification VerificationId
    deriving stock (Data, Eq, Generic, Show)


-- | 観測した状態と時刻。
data Observation = Observation
    { observedAvailability :: Availability
    , observedAt :: UTCTime
    , observationSource :: ObservationSource
    }
    deriving stock (Data, Eq, Generic, Show)


data VerificationKind
    = MetadataRegistered
    | ContentHashVerified
    | StorageObjectExists
    | StorageObjectReadable
    | OriginalFormatReadable
    | RetentionPolicyChecked
    | BackupChecked
    | Searchable
    | RetrievalTested
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 検証の種類に必要な保存先の操作（どれか一つ）。空なら操作に依存しない。
requiredOperations :: VerificationKind -> [StorageOperation]
requiredOperations = \case
    ContentHashVerified -> [ReadObject, VerifyObject]
    StorageObjectExists -> [GetMetadata, ListObjects]
    StorageObjectReadable -> [ReadObject]
    RetentionPolicyChecked -> [CheckRetention]
    RetrievalTested -> [ReadObject]
    OriginalFormatReadable -> [ReadObject]
    MetadataRegistered -> []
    BackupChecked -> []
    Searchable -> []


data FailureReason
    = HashMismatch
    | ObjectNotFound
    | AccessDenied
    | StorageUnreachable
    | ReadError
    | OtherFailure Text
    deriving stock (Data, Eq, Generic, Show)


data VerificationResult
    = Passed
    | Failed FailureReason
    | -- | 実施していない（保存先が対応しない操作など。ST2）
      NotPerformed Text
    deriving stock (Data, Eq, Generic, Show)


-- | 検証の記録（追記のみ）。
data Verification = Verification
    { verificationId :: VerificationId
    , verifiedLocation :: LocationId
    , verificationKind :: VerificationKind
    , verifiedAt :: UTCTime
    , verifiedBy :: Actor
    , verificationMethod :: Text
    , expectedHash :: Maybe ContentHash
    , observedHash :: Maybe ContentHash
    , verificationResult :: VerificationResult
    }
    deriving stock (Data, Eq, Generic, Show)


data LocationStatus = ActiveLocation | Removed Reason
    deriving stock (Data, Eq, Generic, Show)


data StorageLocation = StorageLocation
    { storedLocationId :: LocationId
    , storedLocationInput :: LocationInput
    , storedObservations :: [Observation]
    -- ^ 記録した順の逆（新しく記録したものが先頭）。状態は観測の時刻で決める
    , storedVerifications :: [Verification]
    -- ^ 新しく記録したものが先頭
    , storedLocationStatus :: LocationStatus
    }
    deriving stock (Data, Eq, Generic, Show)


locationId :: StorageLocation -> LocationId
locationId = storedLocationId


locationInput :: StorageLocation -> LocationInput
locationInput = storedLocationInput


locationStatus :: StorageLocation -> LocationStatus
locationStatus = storedLocationStatus


locationObservations :: StorageLocation -> [Observation]
locationObservations = storedObservations


locationVerifications :: StorageLocation -> [Verification]
locationVerifications = storedVerifications


isActiveLocation :: StorageLocation -> Bool
isActiveLocation = (== ActiveLocation) . locationStatus


{- | 現在の状態：観測の時刻が最も新しいもの（ST4）。同じ時刻なら後に記録したもの。
古い成功を後から記録しても、より新しい失敗は上書きされない。
-}
currentObservation :: StorageLocation -> Maybe Observation
currentObservation = listToMaybe . sortOn (Down . observedAt) . storedObservations


-- | 内容のハッシュの一致を最後に確認した時刻（確認していなければ 'Nothing'）。
lastVerifiedAt :: StorageLocation -> Maybe UTCTime
lastVerifiedAt l = case [ verifiedAt v
                        | v <- storedVerifications l
                        , verificationKind v == ContentHashVerified
                        , verificationResult v == Passed
                        ] of
    [] -> Nothing
    ts -> Just (maximum ts)


-- | 登録した時点の状態は申告（'Claimed'）。
registerLocation :: LocationId -> LocationInput -> UTCTime -> StorageLocation
registerLocation i input at = StorageLocation i input [Observation Claimed at Registration] [] ActiveLocation


-- | 検証を記録し、結果から導く状態を観測として足す。
addVerification :: Verification -> StorageLocation -> StorageLocation
addVerification v l =
    l
        { storedVerifications = v : storedVerifications l
        , storedObservations =
            [Observation a (verifiedAt v) (FromVerification (verificationId v)) | Just a <- [availabilityOf v]]
                <> storedObservations l
        }


addObservation :: Availability -> UTCTime -> StorageLocation -> StorageLocation
addObservation a at l = l {storedObservations = Observation a at DirectObservation : storedObservations l}


removeLocation :: Reason -> StorageLocation -> StorageLocation
removeLocation r l = l {storedLocationStatus = Removed r}


isPerformed :: Verification -> Bool
isPerformed v = case verificationResult v of
    NotPerformed _ -> False
    _ -> True


-- | ハッシュの比較と結果の整合：成功ならハッシュが一致し、ハッシュ不一致の失敗なら両方あって異なる。
hashConsistent :: Verification -> Bool
hashConsistent v = case (verificationKind v, verificationResult v) of
    (ContentHashVerified, Passed) -> case (expectedHash v, observedHash v) of
        (Just e, Just o) -> e == o
        _ -> False
    (_, Failed HashMismatch) -> case (expectedHash v, observedHash v) of
        (Just e, Just o) -> e /= o
        _ -> False
    _ -> True


-- | 検証の結果から導く所在の状態。状態に関わらない検証は 'Nothing'。
availabilityOf :: Verification -> Maybe Availability
availabilityOf v = case (verificationKind v, verificationResult v) of
    (ContentHashVerified, Passed) -> Just Verified
    (StorageObjectExists, Passed) -> Just Online
    (StorageObjectReadable, Passed) -> Just Online
    (_, Failed HashMismatch) -> Just Corrupted
    (_, Failed ObjectNotFound) -> Just Missing
    (_, Failed StorageUnreachable) -> Just Unreachable
    (_, Failed AccessDenied) -> Just Unreachable
    (_, Failed ReadError) -> Just Unknown
    (_, Failed (OtherFailure _)) -> Just Unknown
    _ -> Nothing
