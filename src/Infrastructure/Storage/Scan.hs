{- | 保存先の走査と Discovery Lease の利用（設計書 6.21.5、Phase 13 T13-01・T12-02 残り）。

走査の前に担当を判定し（'claimLease'）、自端末が担当なら Lease を告知してから
hushway に候補の列挙とハッシュ計算をさせる。他端末が担当の間は、利用者が
明示的に求めた場合だけ再走査する。候補の絞り込みと同一性の確定は
ドメイン（'narrowCandidates'）が行い、全体のハッシュが一致した原本だけ
所在と検証を記録する。hushway には平文の中身・鍵を渡さない。
-}
module Infrastructure.Storage.Scan
    ( scanOriginals
    , ScanReport (..)
    , ScanOutcomeKind (..)
    )
where

import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Monad (foldM, void)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Timeout (timeout)

import Data.ByteArray.Encoding qualified as BAE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Book (bookEvidence, bookStorage)
import Domain.Shared.Digest (parseSha256)
import Domain.Storage.Discovery
    ( Candidate (..)
    , DiscoveryDecision (..)
    , RescanReason (UserRequested)
    , WantedOriginal (..)
    , identified
    , narrowCandidates
    )
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine
    ( EngineConfig (..)
    , EngineEvents (..)
    , ScanOutcome (..)
    , announceLease
    , scanStorage
    , withEngine
    )
import Infrastructure.Ipc.Message
    ( ScanCandidate (..)
    , ScanFailure (..)
    , parseAddress
    )
import Infrastructure.Membership (membershipAuthenticator)
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Originals
    ( OriginalError (..)
    , recordDiscoveredLocation
    )
import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Sync.Handler (bookSyncHandler, claimLease, discoveryValue)
import Query.NetworkPulse (Telemetry (..))

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


data ScanOutcomeKind
    = -- | 自分が担当として走査した
      ScannedUnderLease
    | -- | 他端末の Lease があるが、利用者の要求で走査した
      ScannedDespiteLease
    | -- | 他端末が担当なので走査しなかった
      WaitingForLease
    deriving stock (Eq, Show)


data ScanReport = ScanReport {
    scanOutcome :: ScanOutcomeKind
    , scanCandidates :: Int
    , scanSkipped :: Int
    , scanTruncated :: Bool
    , scanIdentified :: [(E.EvidenceId, Text)]
    -- ^ 全体のハッシュで特定できた原本と、その場所
    , scanRecorded :: Int
    -- ^ 新しく所在を記録した数
    }
    deriving stock (Eq, Show)


-- | Lease の期間。走査が長引いても担当が移らないよう長めに取る。
leaseDuration :: Num a => a
leaseDuration = 3600


scanOriginals
    :: FilePath
    -- ^ hushway の実行ファイル
    -> KeyStore
    -> UUID
    -> OpenBook
    -> S.StorageId
    -> FilePath
    -- ^ 走査するフォルダ（マウント先）
    -> Bool
    -- ^ 利用者が明示的に再走査を求めたか
    -> IO (Either OriginalError ScanReport)
scanOriginals exe keys peer book storage dir force = do
    claimed <-
        claimLease
            keys
            (openedRoot book)
            peer
            (openedActor book)
            storage
            leaseDuration
            (if force then Just UserRequested else Nothing)
    case claimed of
        Nothing -> pure (Left BadStorageConfig)
        Just (WaitForLease _, _) ->
            pure (Right (ScanReport WaitingForLease 0 0 False [] 0))
        Just (decision, announcement) -> do
            let
                kind = case decision of
                    ScanDespiteLease {} -> ScannedDespiteLease
                    _ -> ScannedUnderLease
            outcome <- runScan exe keys peer book announcement dir
            case outcome of
                Left problem -> pure (Left problem)
                Right (candidates, skipped, truncated) -> do
                    (recorded, found) <- recordIdentified book storage candidates
                    pure
                        ( Right
                            ( ScanReport
                                kind
                                (length candidates)
                                skipped
                                truncated
                                found
                                recorded
                            )
                        )


runScan
    :: FilePath
    -> KeyStore
    -> UUID
    -> OpenBook
    -> Maybe ByteString
    -> FilePath
    -> IO (Either OriginalError ([ScanCandidate], Int, Bool))
runScan exe keys peer book announcement dir = do
    discovery <- discoveryValue keys (openedRoot book) peer actor
    ready <- newEmptyMVar
    let
        config =
            EngineConfig {
                engineExecutable = exe
                , enginePeer = peer
                , engineListen = listenAddress
                , engineDial = []
                , engineAuthenticator = membershipAuthenticator keys (openedRoot book) peer
                , engineDiscovery = discovery
                , engineSync = bookSyncHandler keys (openedRoot book) peer actor
                }
        events =
            EngineEvents
                ( \case
                    Listening _ -> void (tryPutMVar ready ())
                    _ -> pure ()
                )
                (const (pure ()))
    result <- withEngine config events \engine -> do
        -- hushway が名乗る前に指示を送らない。起動しなければ時間切れで失敗にする。
        started <- timeout (30 * 1000000) (takeMVar ready)
        case started of
            Nothing -> pure Nothing
            Just () -> do
                -- 担当の告知を先に送る（認証済みの端末へ。届かなくても走査はする）。
                _announced <- case announcement of
                    Just bytes -> announceLease engine bytes
                    Nothing -> pure False
                scanStorage engine (T.pack dir) (10000, 8, 512 * 1024 * 1024, True)
    pure case result of
        Nothing -> Left (StorageProblem ProviderUnreachable)
        Just (ScanFailed failure) -> Left (StorageProblem (failureError failure))
        Just (ScanDone candidates skipped truncated) ->
            Right
                ( filter ((/= ".owl-storage-id") . scanLocator) candidates
                , fromIntegral skipped
                , truncated
                )
    where
        actor = openedActor book
        -- 走査専用の起動では LAN に待ち受けない。Lease の告知は
        -- discovery の値として保持され、次に端末が繋がったときに伝わる。
        listenAddress = case parseAddress "127.0.0.1:0" of
            Just address -> address
            Nothing -> error "listen address"
        failureError = \case
            ScanRootMissing -> ProviderUnreachable
            ScanRootNotDirectory -> ProviderFailure
            ScanRootUnreadable -> PermissionDenied
            ScanInvalidLimits -> ProviderFailure


{- | 候補を証憑ごとに絞り込み、全体のハッシュで特定できたものだけ所在を記録する。
同じ候補が複数の証憑に一致することはない（ハッシュが同じ証憑は登録時に弾かれる）。
-}
recordIdentified
    :: OpenBook
    -> S.StorageId
    -> [ScanCandidate]
    -> IO (Int, [(E.EvidenceId, Text)])
recordIdentified book storage candidates = do
    (_session, recorded, found) <- foldM step (book, 0, []) evidences
    pure (recorded, found)
    where
        evidences = E.findAllEvidence (bookEvidence (openedState book))
        domainCandidates = map toCandidate candidates
        step (session, recorded, found) evidence = do
            let
                wanted =
                    WantedOriginal {
                        wantedSize = Just (E.artifactSize (E.originalArtifact evidence))
                        , wantedMediaType = Nothing
                        , wantedPartialHash = Nothing
                        , wantedFullHash = E.contentHash evidence
                        }
                result = narrowCandidates wanted domainCandidates
            case identified result of
                Nothing -> pure (session, recorded, found)
                Just candidate -> do
                    let
                        before = length (activeLocations session evidence storage)
                    outcome <-
                        recordDiscoveredLocation
                            session
                            (E.evidenceId evidence)
                            storage
                            (candidateLocator candidate)
                            (E.contentHash evidence)
                    case outcome of
                        Left _ -> pure (session, recorded, found)
                        Right updated ->
                            pure
                                ( updated
                                , recorded
                                    + ( if length (activeLocations updated evidence storage) > before
                                            then 1
                                            else 0
                                      )
                                , found <> [(E.evidenceId evidence, candidateLocator candidate)]
                                )
        activeLocations session evidence storageId =
            [ l
            | l <- S.findActiveLocationsOf (E.evidenceId evidence) (bookStorage (openedState session))
            , S.locationStorage (S.locationInput l) == storageId
            ]


toCandidate :: ScanCandidate -> Candidate
toCandidate candidate =
    Candidate {
        candidateLocator = scanLocator candidate
        , candidateSize = Just (fromIntegral (scanSize candidate))
        , candidateMediaType = Nothing
        , candidatePartialHash =
            Just (TE.decodeUtf8 (BAE.convertToBase BAE.Base16 (scanPartialHash candidate)))
        , candidateFullHash =
            scanFullHash candidate
                >>= parseSha256 . TE.decodeUtf8 . BAE.convertToBase BAE.Base16
        , candidateRegistered = False
        , candidateIndexed = False
        }
