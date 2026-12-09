{- | 証憑の保存先と所在（設計書 6.21, FR-STG-*）。

保存先（Storage Provider）、原本の所在（Storage Location）、原本の検証（Evidence Verification）を扱う。
保存先への実際の読み書きは Infrastructure が行い、ここでは結果を事実として受け取って記録する。通信（Network）とは分ける。

所在の状態は観測した時刻と組で持ち、最も新しい観測で決まる（ST4）。過去の確認を現在の状態として扱わない。
'StorageProvider'・'StorageLocation'・'StorageState' の構成子は公開しない。
-}
module Owl.Domain.Storage
    ( module Owl.Domain.Storage.Provider
    , module Owl.Domain.Storage.Location
    , StorageState
    , emptyStorage
    , findStorage
    , findAllStorage
    , findLocation
    , findLocationsOf
    , findActiveLocationsOf
    , StorageContext (..)
    , StorageCommand (..)
    , StorageEvent (..)
    , StorageError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Owl.Domain.Shared.ContentHash (ContentHash)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Validation (check, toEither)
import Owl.Domain.Storage.Location
import Owl.Domain.Storage.Provider


data StorageState = StorageState
    { providers :: Map StorageId StorageProvider
    , identities :: Map StorageIdentity StorageId
    , locations :: Map LocationId StorageLocation
    , byEvidence :: Map (Id 'KEvidence) (Set LocationId)
    , verificationIds :: Set VerificationId
    }
    deriving stock (Data, Eq, Generic, Show)


emptyStorage :: StorageState
emptyStorage = StorageState Map.empty Map.empty Map.empty Map.empty Set.empty


findStorage :: StorageId -> StorageState -> Maybe StorageProvider
findStorage i = Map.lookup i . providers


findAllStorage :: StorageState -> [StorageProvider]
findAllStorage = Map.elems . providers


findLocation :: LocationId -> StorageState -> Maybe StorageLocation
findLocation i = Map.lookup i . locations


-- | 証憑の原本のすべての所在（削除したものを含む）。
findLocationsOf :: Id 'KEvidence -> StorageState -> [StorageLocation]
findLocationsOf e s =
    [l | i <- maybe [] Set.toList (Map.lookup e (byEvidence s)), Just l <- [Map.lookup i (locations s)]]


findActiveLocationsOf :: Id 'KEvidence -> StorageState -> [StorageLocation]
findActiveLocationsOf e = filter isActiveLocation . findLocationsOf e


-- | 他の集約を読む判断（証憑の原本・保存義務の評価）。
data StorageContext = StorageContext
    { artifactOf :: Id 'KEvidence -> Maybe (Id 'KArtifact, ContentHash)
    -- ^ 証憑の原本とそのハッシュ
    , mayRemoveLocation :: Day -> Id 'KEvidence -> Bool
    -- ^ その日に保存義務を評価し直して、所在を削除してよいか（6.20.6 canRelease。ST3）
    }


data StorageCommand
    = RegisterStorage StorageId StorageInput
    | RegisterLocation LocationId LocationInput UTCTime
    | RecordVerification Verification
    | RecordAvailability LocationId Availability UTCTime
    | -- | 保存義務を評価し直す日
      RemoveLocation LocationId Reason Day
    deriving stock (Data, Eq, Generic, Show)


data StorageEvent
    = StorageRegistered StorageId StorageInput
    | LocationRegistered LocationId LocationInput UTCTime
    | EvidenceVerified Verification
    | AvailabilityObserved LocationId Availability UTCTime
    | LocationRemoved LocationId Reason
    deriving stock (Data, Eq, Generic, Show)


data StorageError
    = DuplicateStorageId StorageId
    | -- | 同じ識別情報の保存先が登録済み（ST6）
      DuplicateStorageIdentity StorageId
    | StorageNotFound StorageId
    | DuplicateLocationId LocationId
    | DuplicateLocation LocationId
    | LocationNotFound LocationId
    | LocationAlreadyRemoved LocationId
    | EvidenceNotFound (Id 'KEvidence)
    | ArtifactMismatch (Id 'KEvidence) (Id 'KArtifact)
    | BlankCustodian
    | DuplicateVerificationId VerificationId
    | -- | 保存先が対応しない操作の結果を成功・失敗として記録しようとした（ST2）
      UnsupportedVerification StorageId VerificationKind
    | -- | 期待するハッシュが原本のハッシュと違う
      UnexpectedExpectedHash VerificationId
    | -- | 成功・失敗とハッシュの比較結果が合わない
      InconsistentHashResult VerificationId
    | -- | 確認済み・不在・破損は検証の記録からだけ導く
      AvailabilityNeedsVerification Availability
    | -- | 保存義務が続く原本の所在は削除できない（E-PRS-002 ObligationActive。ST3）
      ObligationActive (Id 'KEvidence)
    deriving stock (Data, Eq, Generic, Show)


decide :: StorageContext -> StorageCommand -> StorageState -> Either [StorageError] [StorageEvent]
decide context command state = case command of
    RegisterStorage i input ->
        toEither $
            [StorageRegistered i input]
                <$ ( check (isNothing (findStorage i state)) (DuplicateStorageId i)
                        *> traverse_
                            (check False . DuplicateStorageIdentity)
                            (Map.lookup (identity input) (identities state))
                   )
    RegisterLocation i input at -> case artifactOf context (locationEvidence input) of
        Nothing -> Left [EvidenceNotFound (locationEvidence input)]
        Just (artifact, _) ->
            toEither $
                [LocationRegistered i input at]
                    <$ ( check (isNothing (findLocation i state)) (DuplicateLocationId i)
                            *> check
                                (artifact == locationArtifact input)
                                (ArtifactMismatch (locationEvidence input) (locationArtifact input))
                            *> check (isStorageKnown (locationStorage input)) (StorageNotFound (locationStorage input))
                            *> check (not (T.null (T.strip (locationCustodian input)))) BlankCustodian
                            *> traverse_ (check False . DuplicateLocation . locationId) (sameLocation input)
                       )
    RecordVerification v -> withActive (verifiedLocation v) \l ->
        let
            input = locationInput l
            supported =
                maybe
                    False
                    (supportsAny (requiredOperations (verificationKind v)))
                    (findStorage (locationStorage input) state)
            artifactHash = snd <$> artifactOf context (locationEvidence input)
        in
            toEither $
                [EvidenceVerified v]
                    <$ ( check
                            (Set.notMember (verificationId v) (verificationIds state))
                            (DuplicateVerificationId (verificationId v))
                            *> check
                                (supported || not (isPerformed v))
                                (UnsupportedVerification (locationStorage input) (verificationKind v))
                            *> check
                                (all (\h -> Just h == artifactHash) (expectedHash v))
                                (UnexpectedExpectedHash (verificationId v))
                            *> check (hashConsistent v) (InconsistentHashResult (verificationId v))
                       )
    RecordAvailability i availability at -> withActive i \_ ->
        if availability `elem` [Verified, Missing, Corrupted]
            then Left [AvailabilityNeedsVerification availability]
            else Right [AvailabilityObserved i availability at]
    RemoveLocation i r today -> withActive i \l ->
        if mayRemoveLocation context today (locationEvidence (locationInput l))
            then Right [LocationRemoved i r]
            else Left [ObligationActive (locationEvidence (locationInput l))]
    where
        isStorageKnown s = isJust (findStorage s state)
        withActive i k = case findLocation i state of
            Nothing -> Left [LocationNotFound i]
            Just l -> case locationStatus l of
                Removed _ -> Left [LocationAlreadyRemoved i]
                ActiveLocation -> k l
        sameLocation input =
            find
                ( \l ->
                    isActiveLocation l
                        && locationStorage (locationInput l) == locationStorage input
                        && locationLocator (locationInput l) == locationLocator input
                )
                (findLocationsOf (locationEvidence input) state)


applyEvent :: StorageState -> StorageEvent -> StorageState
applyEvent s = \case
    StorageRegistered i input ->
        s
            { providers = Map.insert i (registerStorage i input) (providers s)
            , identities = Map.insert (identity input) i (identities s)
            }
    LocationRegistered i input at ->
        s
            { locations = Map.insert i (registerLocation i input at) (locations s)
            , byEvidence = Map.insertWith Set.union (locationEvidence input) (Set.singleton i) (byEvidence s)
            }
    EvidenceVerified v ->
        (on (verifiedLocation v) (addVerification v))
            { verificationIds = Set.insert (verificationId v) (verificationIds s)
            }
    AvailabilityObserved i a at -> on i (addObservation a at)
    LocationRemoved i r -> on i (removeLocation r)
    where
        on i f = s {locations = Map.adjust f i (locations s)}
