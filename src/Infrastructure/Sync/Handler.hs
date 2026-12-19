{- | 同期の受け渡しの実装（設計書 9.11）。

hushway が運ぶ暗号化オブジェクト・Manifest・原本の区切りを、帳簿の正本とつなぐ。
受信オブジェクトは Quarantine で検証してから昇格し、原本は権限を確かめてから
転送鍵（EEK で包装）で暗号化した区切りで渡す。
-}
module Infrastructure.Sync.Handler
    ( bookSyncHandler
    , claimLease
    , discoveryValue
    , sealEvidencePiece
    , openEvidencePiece
    , evidenceChunkSize
    )
where

import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (NominalDiffTime, getCurrentTime)
import Data.Word (Word64)

import Crypto.Hash qualified as Hash
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (TxHeader (..), bookMembership, bookStorage)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( Permission (..)
    , hasPermissionAt
    , membershipEpoch
    , membershipOrganization
    )
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..))
import Domain.Storage (findStorage)
import Domain.Storage.Discovery
    ( DiscoveryDecision (..)
    , LeaseScope (..)
    , RescanReason
    , decideDiscovery
    )
import Domain.Storage.Provider (StorageId)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.Engine (EvidencePiece (..), SyncHandler (..))
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.Originals (defaultDisk, readLocalOriginal)
import Infrastructure.Storage.Discovery
    ( loadLeaseAnnouncements
    , recordLeaseAnnouncement
    , signLeaseAnnouncement
    , verifyLeaseAnnouncement
    )
import Infrastructure.Sync.Store
    ( ownManifestBytes
    , receiveManifest
    , receiveObject
    , syncObjectBytes
    )

import Infrastructure.Crypto qualified as Crypto
import Infrastructure.Sync.Store qualified as SyncStore


evidenceChunkSize :: Int
evidenceChunkSize = 64 * 1024


-- | mDNS に載せる不透明な組織の値。組織 ID そのものは載せない（9.10.1）。
discoveryValue :: KeyStore -> FilePath -> UUID.UUID -> Actor -> IO ByteString
discoveryValue keys root peer actor = do
    opened <- openBook keys peer actor root
    pure case opened of
        Right b
            | Just (Id org) <- membershipOrganization (bookMembership (openedState b)) ->
                BA.convert (Hash.hashWith Hash.SHA256 (TE.encodeUtf8 ("owl/discovery/1" <> UUID.toText org)))
        _ -> BS.empty


bookSyncHandler :: KeyStore -> FilePath -> UUID.UUID -> Actor -> SyncHandler
bookSyncHandler keys root peer actor =
    SyncHandler {
        syncInventory = SyncStore.syncInventory root
        , syncObject = syncObjectWithPriority keys root peer actor
        , syncManifest = ownManifestBytes keys root peer
        , syncReceived = \from objectId body -> do
            _ <- receiveObject keys root peer from objectId body
            pure ()
        , syncReceivedManifest = \from body -> do
            _ <- receiveManifest keys root peer from body
            pure ()
        , syncEvidence = serveEvidence keys root peer actor
        , syncEvidenceChunk = const (pure ())
        , syncEvidenceFailed = \_ _ _ -> pure ()
        , syncAuthenticated = const (pure ())
        , syncLeaseAnnounced = receiveLease keys root peer actor
        }


serveEvidence
    :: KeyStore
    -> FilePath
    -> UUID.UUID
    -> Actor
    -> UUID.UUID
    -> UUID.UUID
    -> Word64
    -> IO (Either Word64 EvidencePiece)
serveEvidence keys root peer actor requester evidence offset = do
    opened <- openBook keys peer actor root
    case opened of
        Left _ -> pure (Left 1)
        Right b
            | not
                ( hasPermissionAt
                    (Id requester)
                    RetrieveEvidence
                    (membershipEpoch (bookMembership (openedState b)))
                    (bookMembership (openedState b))
                ) ->
                pure (Left 2)
            | otherwise -> do
                bytes <- readLocalOriginal b (defaultDisk b) (Id evidence)
                case bytes of
                    Nothing -> pure (Left 3)
                    Just whole
                        | offset > fromIntegral (BS.length whole) -> pure (Left 4)
                        | otherwise -> do
                            let
                                chunk =
                                    BS.take evidenceChunkSize (BS.drop (fromIntegral offset) whole)
                            sealed <- sealEvidencePiece keys b evidence offset (fromIntegral (BS.length whole)) chunk
                            pure case sealed of
                                Nothing -> Left 5
                                Just (wrapped, nonce, ciphertext, hash) ->
                                    Right
                                        EvidencePiece {
                                            piecePeer = peer
                                            , pieceEvidence = evidence
                                            , pieceOffset = offset
                                            , pieceTotal = fromIntegral (BS.length whole)
                                            , pieceWrappedKey = wrapped
                                            , pieceNonce = nonce
                                            , pieceCiphertext = ciphertext
                                            , pieceHash = hash
                                            }


-- | 転送鍵を作り EEK で包装し、区切りを暗号化する。ChunkHash は暗号文の SHA-256。
sealEvidencePiece
    :: KeyStore
    -> OpenBook
    -> UUID.UUID
    -> Word64
    -> Word64
    -> ByteString
    -> IO (Maybe (ByteString, ByteString, ByteString, ByteString))
sealEvidencePiece keys b evidence offset total chunk = do
    eek <- evidenceKey keys b
    case eek of
        Nothing -> pure Nothing
        Just key -> do
            transferKey <- getRandomBytes 32 :: IO ScrubbedBytes
            wrapped <- Crypto.seal key (aad evidence offset total) (BA.convert transferKey :: ByteString)
            sealed <- Crypto.seal transferKey (aad evidence offset total) chunk
            pure case (wrapped, sealed) of
                (Right (wrapNonce, wrappedKey), Right (nonce, ciphertext)) ->
                    Just
                        ( wrapNonce <> wrappedKey
                        , nonce
                        , ciphertext
                        , BA.convert (Hash.hashWith Hash.SHA256 ciphertext)
                        )
                _ -> Nothing


openEvidencePiece
    :: KeyStore -> OpenBook -> EvidencePiece -> IO (Maybe ByteString)
openEvidencePiece keys b piece
    | BA.convert (Hash.hashWith Hash.SHA256 (pieceCiphertext piece)) /= pieceHash piece =
        pure Nothing
    | otherwise = do
        eek <- evidenceKey keys b
        pure case eek of
            Nothing -> Nothing
            Just key -> do
                let
                    (wrapNonce, wrappedKey) = BS.splitAt 24 (pieceWrappedKey piece)
                    aad' = aad (pieceEvidence piece) (pieceOffset piece) (pieceTotal piece)
                transferKey <- either (const Nothing) Just (Crypto.open key wrapNonce aad' wrappedKey)
                either
                    (const Nothing)
                    Just
                    (Crypto.open (BA.convert transferKey) (pieceNonce piece) aad' (pieceCiphertext piece))


aad :: UUID.UUID -> Word64 -> Word64 -> ByteString
aad evidence offset total =
    TE.encodeUtf8
        ( "owl/evidence-transfer/1"
            <> UUID.toText evidence
            <> ":"
            <> T.pack (show offset <> ":" <> show total)
        )


evidenceKey :: KeyStore -> OpenBook -> IO (Maybe ScrubbedBytes)
evidenceKey keys b = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repository) -> go 1 Nothing
        where
            go version latest
                | version > 10000 = pure latest
                | otherwise =
                    readKey keys repository (openedPeer b) (EvidenceKey version) >>= \case
                        Right (Just key) -> go (version + 1) (Just key)
                        _ -> pure latest


{- | Discovery Lease の告知を受け取る（6.21.5）。

署名・Membership・組織と帳簿の範囲・保存先の存在を検証できた告知だけを
ローカルに保存する。検証できない告知は黙って捨てる（担当の判定に使わない）。
-}
receiveLease
    :: KeyStore -> FilePath -> UUID.UUID -> Actor -> UUID.UUID -> ByteString -> IO ()
receiveLease keys root peer actor _from announcement = do
    opened <- openBook keys peer actor root
    case opened of
        Right b
            | Just org <- membershipOrganization (bookMembership (openedState b))
            , Just book <- openedRepository b
            , Just _lease <-
                verifyLeaseAnnouncement
                    (bookMembership (openedState b))
                    org
                    book
                    (\storage -> maybe False (const True) (findStorage storage (bookStorage (openedState b))))
                    announcement -> do
                now <- getCurrentTime
                _ <- recordLeaseAnnouncement root now announcement
                pure ()
        _ -> pure ()


{- | 保存先の探索担当を決める（6.21.5）。

保存済みの検証済み告知から判定し、自端末が担当になるときは Lease に署名して
保存し、告知のバイト列を返す（呼び出し側が 'Infrastructure.Engine.announceLease'
で認証済みの端末へ送る）。他端末が担当の間は理由があるときだけ走査してよい。
組織・保存先が無い、署名鍵が読めないときは 'Nothing'（担当にならない）。
-}
claimLease
    :: KeyStore
    -> FilePath
    -> UUID.UUID
    -> Actor
    -> StorageId
    -> NominalDiffTime
    -> Maybe RescanReason
    -> IO (Maybe (DiscoveryDecision, Maybe ByteString))
claimLease keys root peer actor storage duration reason = do
    opened <- openBook keys peer actor root
    case opened of
        Right b
            | Just org <- membershipOrganization (bookMembership (openedState b))
            , Just book@(Id repository) <- openedRepository b
            , Just _provider <- findStorage storage (bookStorage (openedState b)) -> do
                stored <- loadLeaseAnnouncements root
                let
                    known =
                        mapMaybe
                            ( verifyLeaseAnnouncement
                                (bookMembership (openedState b))
                                org
                                book
                                (\candidate -> maybe False (const True) (findStorage candidate (bookStorage (openedState b))))
                            )
                            stored
                now <- getCurrentTime
                case decideDiscovery now duration reason (Id peer) (LeaseScope org book storage) known of
                    Left _ -> pure Nothing
                    Right decision@(ScanUnderLease lease) -> do
                        seed <- readKey keys repository peer SigningKey
                        case seed of
                            Right (Just secret)
                                | Just announcement <-
                                    signLeaseAnnouncement (BA.convert secret) lease -> do
                                    _ <- recordLeaseAnnouncement root now announcement
                                    pure (Just (decision, Just announcement))
                            _ -> pure Nothing
                    Right decision -> pure (Just (decision, Nothing))
        _ -> pure Nothing


{- | 転送するオブジェクトと、その優先クラス（9.11.5）。
構成員の変更・利用者の構成の変更を含む Tx は優先する。鍵の更新は
Envelope の鍵の版で表れ Tx には現れないため、ここでは構成員の変更だけを見る。
-}
syncObjectWithPriority
    :: KeyStore -> FilePath -> UUID.UUID -> Actor -> UUID.UUID -> IO (Maybe (Bool, ByteString))
syncObjectWithPriority keys root peer actor objectId = do
    bytes <- syncObjectBytes root objectId
    case bytes of
        Nothing -> pure Nothing
        Just body -> do
            opened <- openBook keys peer actor root
            let
                priority = case opened of
                    Right b ->
                        any
                            ( \(header, events) ->
                                txId header == Id objectId
                                    && any isPriorityEvent events
                            )
                            (openedTxHistory b)
                    Left _ -> False
            pure (Just (priority, body))
    where
        isPriorityEvent = \case
            MembershipEvent _ -> True
            ActorEvent _ -> True
            _ -> False
