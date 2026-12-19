{- | 端末の登録・失効・ペアリングの実行（設計書 6.22・9.8.3・9.8.4・9.10.3）。

判断は 'Domain.Membership' とアプリケーション層のユースケースが行い、ここでは
鍵の包装・配布、hushway との認証の仲立ち、復旧コードによる鍵の更新を組み合わせる。
招待の秘密は招待したプロセスのメモリにだけ置き、記録しない。
-}
module Infrastructure.OpenBook.Peers
    ( PeerError (..)
    , ensureOrganization
    , peerMembers
    , inviteAndWait
    , joinWithInvite
    , changePeerRole
    , revokeWithRotation
    , rotateWithDistribution
    , recoverOwnership
    , InviteCode (..)
    , decodeInviteCode
    , encodeInviteCode
    , parsePeerAddress
    )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Control.Monad (unless, void)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value (..), object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import System.Timeout (timeout)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS

import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError (..))
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.CreateOrganization (createOrganization)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RecordInvitationFailure (recordInvitationFailure)
import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.Membership.AddPeer (AddPeerRequest (..))
import Application.Port.Membership.ChangePeerRole (ChangePeerRoleRequest (..))
import Application.Port.Membership.InvitePeer
    ( InvitePeerRequest (..)
    , InvitePeerResponse (..)
    )
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RecordInvitationFailure (RecordInvitationFailureRequest (..))
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Book (BookError (..), BookId, BookState, bookMembership)
import Domain.Membership
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason)
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored)
import Infrastructure.Crypto.KeyStore (KeySlot (..), readKey)
import Infrastructure.Crypto.Recovery (verifyRecoveryPackage)
import Infrastructure.Engine
    ( Authenticator (..)
    , EngineConfig (..)
    , EngineEvents (..)
    , noSync
    , withEngine
    )
import Infrastructure.Ipc.Message (Address, Exporter, exporterBytes, parseAddress)
import Infrastructure.Membership
import Infrastructure.OpenBook.Session
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Query.NetworkPulse (ConnRole (..), Telemetry (..))

import Application.Command.Membership.ChangePeerRole qualified as ChangeRoleCmd
import Application.Port.Membership.ChangePeerRole qualified as ChangePeerRolePort


-- | 端末の操作の失敗。表示文面はプレゼンテーション層が決める。
data PeerError
    = PeerNoBook
    | PeerNoOrganization
    | PeerBookMismatch
    | PeerAlreadyJoined
    | PeerFailure Failure
    | PeerStore StoreError
    | PeerPairingFailed
    | PeerInviteExpired
    | PeerRecoveryCodeMismatch
    | PeerKeyUnavailable
    deriving stock (Eq, Show)


membershipOf :: OpenBook -> MembershipState
membershipOf = bookMembership . openedState


-- | 組織がなければ、Root 鍵を持つこの端末を最初の Owner として組織を作る。
ensureOrganization :: OpenBook -> IO (Either PeerError OpenBook)
ensureOrganization session
    | isNothing (openedRepository session) = pure (Left PeerNoBook)
    | isJust (membershipOrganization (membershipOf session)) = pure (Right session)
    | otherwise =
        runUseCase session createOrganization >>= \case
            Right (session', _) -> pure (Right session')
            Left (Refused (Rejected [FounderUnavailable])) -> pure (Left PeerNoOrganization)
            Left failure -> pure (Left (PeerFailure failure))


{- | すべての登録期間（失効済みを含む）と現在の Epoch。
| アドレス（ホスト:ポート）を読む。
-}
parsePeerAddress :: Text -> Maybe Address
parsePeerAddress = parseAddress


peerMembers :: OpenBook -> (Maybe OrganizationId, Epoch, [Member])
peerMembers session =
    ( membershipOrganization membership
    , membershipEpoch membership
    , findAllMembers membership
    )
    where
        membership = membershipOf session


-- | ユースケースを実行し、失敗を 'PeerError' に寄せる。
useCase
    :: OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either PeerError (OpenBook, r))
useCase session action =
    runUseCase session action >>= \case
        Right done -> pure (Right done)
        Left failure -> pure (Left (PeerFailure failure))


{- | 招待を発行し、新しい端末が参加するまで待ち受ける（9.10.3）。

招待コードは @showCode@ で表示し、参加する端末の公開鍵の指紋は @approve@ で承認を受ける。
承認しなければ登録しない。招待の期限が過ぎれば終わる。
-}
inviteAndWait
    :: FilePath
    -- ^ hushway の実行ファイル
    -> OpenBook
    -> Address
    -- ^ 待ち受けるアドレス
    -> Text
    -- ^ 招待コードに書く、この端末のアドレス
    -> MemberRole
    -> (Text -> IO ())
    -- ^ 招待コードの表示
    -> (Text -> IO Bool)
    -- ^ 指紋の承認
    -> IO (Either PeerError (OpenBook, PeerId))
inviteAndWait exe session0 listen address role showCode approve = do
    ensured <- ensureOrganization session0
    case ensured of
        Left e -> pure (Left e)
        Right session -> case (openedRepository session, membershipOrganization (membershipOf session)) of
            (Just book, Just org) -> do
                secretBytes <- getRandomBytes 32
                case mkInvitationSecret secretBytes of
                    Nothing -> pure (Left PeerKeyUnavailable)
                    Just secret -> do
                        now <- getCurrentTime
                        let
                            expires = addUTCTime (15 * 60) now
                        issued <-
                            useCase
                                session
                                ( \env state ->
                                    invitePeer
                                        env
                                        state
                                        (InvitePeerRequest expires (hashInvitationSecret secret))
                                )
                        case issued of
                            Left e -> pure (Left e)
                            Right (session', response) -> do
                                let
                                    invite = responseInvite response
                                showCode
                                    ( encodeInviteCode
                                        (InviteCode org book invite secret expires address)
                                    )
                                waitForJoin exe session' book org invite secret expires listen role approve
            _ -> pure (Left PeerNoOrganization)


waitForJoin
    :: FilePath
    -> OpenBook
    -> BookId
    -> OrganizationId
    -> InviteId
    -> InvitationSecret
    -> UTCTime
    -> Address
    -> MemberRole
    -> (Text -> IO Bool)
    -> IO (Either PeerError (OpenBook, PeerId))
waitForJoin exe session book@(Id repository) org invite secret expires listen role approve = do
    sessionRef <- newIORef session
    responseRef <- newIORef Nothing
    done <- newEmptyMVar
    let
        keys = openedKeys session
        peer = openedPeer session
        authenticator =
            Authenticator {
                authProve = \exporter connRole claimed ->
                    proveSelf keys repository peer org book sessionRef exporter connRole claimed
                , authVerify = \exporter _connRole claimed proof ->
                    verifyJoiner
                        sessionRef
                        responseRef
                        done
                        book
                        org
                        invite
                        secret
                        role
                        approve
                        exporter
                        claimed
                        proof
                , authPair = \_ -> readIORef responseRef
                , authPaired = \_ payload ->
                    if payload == pairAck
                        then do
                            current <- readIORef sessionRef
                            _ <- tryPutMVar done (Right current)
                            pure Nothing
                        else pure Nothing
                }
        config = EngineConfig exe peer listen [] authenticator BS.empty noSync
        events =
            EngineEvents
                ( \case
                    Closed _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    AuthRejected _ _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    _ -> pure ()
                )
                (\_ -> void (tryPutMVar done (Left PeerPairingFailed)))
    now <- getCurrentTime
    let
        remaining = max 1 (ceiling (diffUTCTime expires now) + 30) :: Int
    result <-
        timeout (remaining * 1000000) $
            withEngine config events \_engine -> takeMVar done
    case result of
        Nothing -> pure (Left PeerInviteExpired)
        Just (Left e) -> pure (Left e)
        Just (Right session') ->
            case findInvite invite (membershipOf session') of
                Just found
                    | InviteUsed joined <- inviteOutcome found ->
                        pure (Right (session', joined))
                _ -> pure (Left PeerPairingFailed)


pairAck :: ByteString
pairAck = "owl/pair-ack/1"


-- | 自端末の証明（招待側・参加側の双方で使う）。
proveSelf
    :: KeyStore
    -> UUID
    -> UUID
    -> OrganizationId
    -> BookId
    -> IORef OpenBook
    -> Exporter'
    -> ConnRole
    -> UUID
    -> IO (Maybe ByteString)
proveSelf keys repository peer org book sessionRef exporter connRole claimed = do
    session <- readIORef sessionRef
    seed <- readKey keys repository peer SigningKey
    pure case seed of
        Right (Just secret) ->
            signPeerProof
                secret
                (exporterBytes exporter)
                peer
                claimed
                org
                book
                (membershipEpoch (membershipOf session))
                connRole
        _ -> Nothing


type Exporter' = Exporter


verifyJoiner
    :: IORef OpenBook
    -> IORef (Maybe ByteString)
    -> MVar (Either PeerError OpenBook)
    -> BookId
    -> OrganizationId
    -> InviteId
    -> InvitationSecret
    -> MemberRole
    -> (Text -> IO Bool)
    -> Exporter'
    -> UUID
    -> ByteString
    -> IO Bool
verifyJoiner sessionRef responseRef done book org invite secret role approve exporter claimed proof =
    case decodePairRequest proof of
        Nothing -> recordFailure >> pure False
        Just (requestInvite, requestPeer, signing, exchange, offeredHmac)
            | requestInvite /= invite || requestPeer /= Id claimed ->
                recordFailure >> pure False
            | not
                ( BA.constEq
                    offeredHmac
                    (pairingHmac secret (exporterBytes exporter) invite signing exchange)
                ) ->
                recordFailure >> pure False
            | otherwise -> do
                approved <- approve (keyFingerprint signing exchange)
                if not approved
                    then pure False
                    else do
                        session <- readIORef sessionRef
                        added <-
                            useCase
                                session
                                ( \env state ->
                                    addPeer
                                        env
                                        state
                                        (AddPeerRequest invite secret (Id claimed) signing exchange role)
                                )
                        case added of
                            Left e -> do
                                _ <- tryPutMVar done (Left e)
                                pure False
                            Right (session', _) -> do
                                writeIORef sessionRef session'
                                prepared <- preparePairResponse session' book org (Id claimed) exchange
                                case prepared of
                                    Left e -> do
                                        _ <- tryPutMVar done (Left e)
                                        pure False
                                    Right payload -> do
                                        writeIORef responseRef (Just payload)
                                        pure True
    where
        recordFailure = do
            session <- readIORef sessionRef
            recorded <-
                useCase
                    session
                    (\env state -> recordInvitationFailure env state (RecordInvitationFailureRequest invite))
            case recorded of
                Right (session', _) -> writeIORef sessionRef session'
                Left _ -> pure ()


-- | 登録した端末へ渡す値：構成員の一覧と、包装された鍵。鍵は正本にも置く。
preparePairResponse
    :: OpenBook
    -> BookId
    -> OrganizationId
    -> PeerId
    -> MemberExchangeKey
    -> IO (Either PeerError ByteString)
preparePairResponse session book@(Id repository) org joined exchange = do
    let
        membership = membershipOf session
        members = findAllMembers membership
    wrapped <-
        wrapKeysForMember
            (openedKeys session)
            repository
            (openedPeer session)
            org
            (membershipEpoch membership)
            joined
            exchange
            (membershipDataKeyVersion membership)
    case wrapped of
        Left _ -> pure (Left PeerKeyUnavailable)
        Right envelopes -> do
            writeKeyEnvelopes (openedRoot session) envelopes
            pinned <- writeTrustedPins (openedKeys session) repository (openedPeer session) members
            case pinned of
                Left _ -> pure (Left PeerKeyUnavailable)
                Right () ->
                    pure
                        ( Right
                            ( LBS.toStrict
                                ( canonicalJson
                                    ( object
                                        [ "format" .= (1 :: Int)
                                        , "kind" .= ("PairResponse" :: Text)
                                        , "organization" .= toStored org
                                        , "book" .= toStored book
                                        , "epoch" .= toStored (membershipEpoch membership)
                                        , "members" .= map memberValue members
                                        , "envelopes" .= map encodeKeyEnvelope envelopes
                                        ]
                                    )
                                )
                            )
                        )


memberValue :: Member -> Value
memberValue member =
    object
        [ "peer" .= toStored (memberPeer member)
        , "signing" .= toStored (memberSigningKey member)
        , "exchange" .= toStored (memberExchangeKey member)
        , "role" .= toStored (memberRole member)
        , "grantedAt" .= toStored (memberGrantedAt member)
        , "revokedAt" .= maybe Null (toStored . fst) (memberRevokedAt member)
        ]


decodePairRequest
    :: ByteString -> Maybe (InviteId, PeerId, MemberSigningKey, MemberExchangeKey, ByteString)
decodePairRequest bytes = do
    value <- Aeson.decodeStrict bytes
    Aeson.parseMaybe
        ( Aeson.withObject "PairRequest" \o -> do
            format <- o .: "format"
            kind <- o .: "kind"
            unless (format == (1 :: Int) && kind == ("PairRequest" :: Text)) (fail "PairRequest でない")
            (,,,,)
                <$> field o "invite"
                <*> field o "peer"
                <*> field o "signing"
                <*> field o "exchange"
                <*> field o "hmac"
        )
        value
    where
        field o k = o .: k >>= either fail pure . parseStored


{- | 招待コードで参加する（9.10.3）。帳簿の複製がこの端末にあることが前提で、
包装された鍵を開いて帳簿が読め、自分が構成員であることを確かめてから成功とする。
-}
joinWithInvite
    :: FilePath
    -> KeyStore
    -> UUID
    -- ^ 自端末
    -> FilePath
    -- ^ 帳簿の複製
    -> InviteCode
    -> (Text -> IO ())
    -- ^ 自端末の公開鍵の指紋の表示
    -> IO (Either PeerError Epoch)
joinWithInvite exe keys peer root code showFingerprint = do
    identity <- loadIdentity root
    case identity of
        Left e -> pure (Left (PeerStore e))
        Right Nothing -> pure (Left PeerNoBook)
        Right (Just book@(Id repository))
            | book /= codeBook code -> pure (Left PeerBookMismatch)
            | otherwise -> do
                now <- getCurrentTime
                if now >= codeExpiresAt code
                    then pure (Left PeerInviteExpired)
                    else case parseAddress (codeAddress code) of
                        Nothing -> pure (Left PeerPairingFailed)
                        Just address -> do
                            ensured <- ensurePeerKeys keys repository peer
                            case ensured of
                                Left _ -> pure (Left PeerKeyUnavailable)
                                Right (signing, exchange) -> do
                                    showFingerprint (keyFingerprint signing exchange)
                                    dialJoin exe keys peer root book address signing exchange code


dialJoin
    :: FilePath
    -> KeyStore
    -> UUID
    -> FilePath
    -> BookId
    -> Address
    -> MemberSigningKey
    -> MemberExchangeKey
    -> InviteCode
    -> IO (Either PeerError Epoch)
dialJoin exe keys peer root book address signing exchange code = do
    done <- newEmptyMVar
    let
        authenticator =
            Authenticator {
                authProve = \exporter _connRole _claimed ->
                    pure
                        ( Just
                            ( LBS.toStrict
                                ( canonicalJson
                                    ( object
                                        [ "format" .= (1 :: Int)
                                        , "kind" .= ("PairRequest" :: Text)
                                        , "invite" .= toStored (codeInvite code)
                                        , "peer" .= toStored (Id peer :: PeerId)
                                        , "signing" .= toStored signing
                                        , "exchange" .= toStored exchange
                                        , "hmac"
                                            .= toStored
                                                ( pairingHmac
                                                    (codeSecret code)
                                                    (exporterBytes exporter)
                                                    (codeInvite code)
                                                    signing
                                                    exchange
                                                )
                                        ]
                                    )
                                )
                            )
                        )
                , authVerify = verifyInviter keys peer root code
                , authPair = \_ -> pure Nothing
                , authPaired = \claimed payload -> do
                    accepted <- acceptPairResponse keys peer root book code claimed payload
                    _ <- tryPutMVar done accepted
                    pure (either (const Nothing) (const (Just pairAck)) accepted)
                }
        listen = case parseAddress "0.0.0.0:0" of
            Just a -> a
            Nothing -> address
        config = EngineConfig exe peer listen [address] authenticator BS.empty noSync
        events =
            EngineEvents
                ( \case
                    Closed _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    AuthRejected _ _ -> void (tryPutMVar done (Left PeerPairingFailed))
                    _ -> pure ()
                )
                (\_ -> void (tryPutMVar done (Left PeerPairingFailed)))
    now <- getCurrentTime
    let
        remaining = max 10 (ceiling (diffUTCTime (codeExpiresAt code) now) + 30) :: Int
    result <-
        timeout (remaining * 1000000) $
            withEngine config events \_engine -> do
                outcome <- takeMVar done
                -- 受け取りの知らせが届くまで少し待つ
                threadDelay 1000000
                pure outcome
    pure (maybe (Left PeerInviteExpired) id result)


{- | 招待した端末の証明。帳簿の複製が読めて構成員が分かれば署名を確かめる。
読めなければ、受け取った鍵で帳簿が読めること自体を後で確かめる（'acceptPairResponse'）。
-}
verifyInviter
    :: KeyStore
    -> UUID
    -> FilePath
    -> InviteCode
    -> Exporter'
    -> ConnRole
    -> UUID
    -> ByteString
    -> IO Bool
verifyInviter keys peer root code exporter connRole claimed proof = do
    loaded <- loadBook keys root peer
    pure case loaded of
        Right stored
            | Just book <- storedBookId stored
            , membershipOrganization membership == Just (codeOrganization code)
            , isJust (currentMember (Id claimed) membership) ->
                verifyPeerProof
                    membership
                    (codeOrganization code)
                    book
                    peer
                    connRole
                    claimed
                    (exporterBytes exporter)
                    proof
            where
                membership = bookMembership (storedState stored)
        _ -> True


-- | 受け取った構成員の一覧と包装された鍵を確かめ、帳簿が読めることを確かめる。
acceptPairResponse
    :: KeyStore
    -> UUID
    -> FilePath
    -> BookId
    -> InviteCode
    -> UUID
    -> ByteString
    -> IO (Either PeerError Epoch)
acceptPairResponse keys peer root book@(Id repository) code claimed payload =
    case decodePairResponse payload of
        Nothing -> pure (Left PeerPairingFailed)
        Just (org, responseBook, members, envelopes)
            | org /= codeOrganization code || responseBook /= book ->
                pure (Left PeerPairingFailed)
            | otherwise -> do
                pinned <- writeTrustedPins keys repository peer members
                case pinned of
                    Left _ -> pure (Left PeerPairingFailed)
                    Right () -> do
                        -- 構成員の一覧だけから作った Membership で、包装した端末の権限と署名を確かめる
                        let
                            provisional =
                                membershipFromSegments
                                    org
                                    (dummyRootKey)
                                    (maximumEpoch members)
                                    1
                                    members
                        accepted <- acceptKeyEnvelopes keys repository peer provisional envelopes
                        case accepted of
                            Left _ -> pure (Left PeerPairingFailed)
                            Right () -> do
                                writeKeyEnvelopes root envelopes
                                loaded <- loadBook keys root peer
                                -- 手元の複製は PeerAdded より前のことがある。参加の根拠は
                                -- 受け取った構成員の一覧（署名と権限を検証済み）と、
                                -- 受け取った鍵で複製が読めること
                                pure case loaded of
                                    Right stored
                                        | membershipOrganization membership == Just org
                                        , isJust (currentMember (Id peer) provisional)
                                        , hasPermissionAt
                                            (Id claimed)
                                            ManageMembership
                                            (membershipEpoch provisional)
                                            provisional ->
                                            Right (membershipEpoch provisional)
                                        where
                                            membership = bookMembership (storedState stored)
                                    _ -> Left PeerPairingFailed
    where
        dummyRootKey =
            maybe (error "root key") id (mkOrganizationRootKey (BS.replicate 32 0))
        maximumEpoch members =
            foldl' max (Epoch 1) (map memberGrantedAt members)


decodePairResponse
    :: ByteString -> Maybe (OrganizationId, BookId, [Member], [KeyEnvelope])
decodePairResponse bytes = do
    value <- Aeson.decodeStrict bytes
    Aeson.parseMaybe
        ( Aeson.withObject "PairResponse" \o -> do
            format <- o .: "format"
            kind <- o .: "kind"
            unless (format == (1 :: Int) && kind == ("PairResponse" :: Text)) (fail "PairResponse でない")
            org <- field o "organization"
            book <- field o "book"
            memberValues <- o .: "members"
            members <- traverse decodeMember memberValues
            envelopeValues <- o .: "envelopes"
            envelopes <- traverse (either fail pure . decodeKeyEnvelope) envelopeValues
            pure (org, book, members, envelopes)
        )
        value
    where
        field o k = o .: k >>= either fail pure . parseStored
        decodeMember = Aeson.withObject "member" \o -> do
            peer <- field o "peer"
            signing <- field o "signing"
            exchange <- field o "exchange"
            role <- field o "role"
            granted <- field o "grantedAt"
            revoked <-
                o .: "revokedAt" >>= \case
                    Null -> pure Nothing
                    v -> Just <$> either fail pure (parseStored v)
            pure (memberFrom peer signing exchange role granted revoked)


memberFrom
    :: PeerId -> MemberSigningKey -> MemberExchangeKey -> MemberRole -> Epoch -> Maybe Epoch -> Member
memberFrom = mkMemberSegment


changePeerRole :: OpenBook -> PeerId -> MemberRole -> IO (Either PeerError (OpenBook, Epoch))
changePeerRole session peer role = do
    ensured <- ensureOrganization session
    case ensured of
        Left e -> pure (Left e)
        Right session' ->
            fmap (fmap responseEpoch')
                <$> useCase
                    session'
                    (\env state -> ChangeRoleCmd.changePeerRole env state (ChangePeerRoleRequest peer role))
    where
        responseEpoch' = ChangePeerRolePort.responseEpoch


{- | 端末を失効させ、鍵を更新して残りの端末へ配る（9.8.4）。
復旧コードが正しいことを先に確かめる。失効後の記録は新しい版の鍵で暗号化される。
-}
revokeWithRotation
    :: OpenBook -> PeerId -> Reason -> RecoveryCode -> IO (Either PeerError (OpenBook, Epoch))
revokeWithRotation session0 target reason code = do
    ensured <- ensureOrganization session0
    case ensured of
        Left e -> pure (Left e)
        Right session -> case openedRepository session of
            Nothing -> pure (Left PeerNoBook)
            Just (Id repository) -> do
                package <- readStrict (recoveryFile (openedRoot session))
                verified <-
                    verifyRecoveryPackage (openedKeys session) repository (openedPeer session) code package
                if not verified
                    then pure (Left PeerRecoveryCodeMismatch)
                    else do
                        let
                            newVersion = membershipDataKeyVersion (membershipOf session) + 1
                        revoked <-
                            useCase
                                session
                                ( \env state ->
                                    revokePeer
                                        env
                                        state
                                        (RevokePeerRequest target reason newVersion)
                                )
                        case revoked of
                            Left e -> pure (Left e)
                            Right (session', _) -> do
                                rotated <-
                                    rotateBookKeys
                                        (openedKeys session')
                                        (openedRoot session')
                                        (openedPeer session')
                                        code
                                case rotated of
                                    Left e -> pure (Left (PeerStore e))
                                    Right version
                                        | version /= newVersion -> pure (Left PeerKeyUnavailable)
                                        | otherwise -> do
                                            distributed <- distributeEnvelopes session'
                                            case distributed of
                                                Left e -> pure (Left e)
                                                Right () ->
                                                    pure
                                                        ( Right
                                                            ( session'
                                                            , membershipEpoch (membershipOf session')
                                                            )
                                                        )


-- | 鍵を更新し、記録して、他の構成員へ新しい版を配る（9.8.4）。
rotateWithDistribution
    :: OpenBook -> RecoveryCode -> IO (Either PeerError (OpenBook, Word32))
rotateWithDistribution session0 code = do
    ensured <- ensureOrganization session0
    case ensured of
        Left e -> pure (Left e)
        Right session -> do
            rotated <-
                rotateBookKeys (openedKeys session) (openedRoot session) (openedPeer session) code
            case rotated of
                Left e -> pure (Left (PeerStore e))
                Right version -> do
                    reopened <-
                        openBook (openedKeys session) (openedPeer session) (openedActor session) (openedRoot session)
                    case reopened of
                        Left e -> pure (Left (PeerStore e))
                        Right session' -> do
                            recorded <-
                                useCase
                                    session'
                                    ( \env state ->
                                        recordDataKeyRotation
                                            env
                                            state
                                            (RecordDataKeyRotationRequest version)
                                    )
                            case recorded of
                                Left e -> pure (Left e)
                                Right (session'', _) -> do
                                    distributed <- distributeEnvelopes session''
                                    pure ((session'', version) <$ distributed)


-- | 現在の構成員（自端末以外）へ、すべての版の鍵を包装して正本に置く。
distributeEnvelopes :: OpenBook -> IO (Either PeerError ())
distributeEnvelopes session = case (openedRepository session, membershipOrganization membership) of
    (Just (Id repository), Just org) -> do
        results <- traverse distribute targets
        pure (sequence_ results)
        where
            targets =
                [ member
                | member <- findAllMembers membership
                , isNothing (memberRevokedAt member)
                , memberPeer member /= Id (openedPeer session)
                ]
            distribute member = do
                wrapped <-
                    wrapKeysForMember
                        (openedKeys session)
                        repository
                        (openedPeer session)
                        org
                        (membershipEpoch membership)
                        (memberPeer member)
                        (memberExchangeKey member)
                        (membershipDataKeyVersion membership)
                case wrapped of
                    Left _ -> pure (Left PeerKeyUnavailable)
                    Right envelopes -> Right () <$ writeKeyEnvelopes (openedRoot session) envelopes
    _ -> pure (Left PeerNoOrganization)
    where
        membership = membershipOf session


{- | Organization Root 鍵で新しい Owner として復旧する（9.8.5）。
既存の構成員はすべて失効し、鍵も更新する。
-}
recoverOwnership
    :: KeyStore -> UUID -> FilePath -> RecoveryCode -> IO (Either PeerError Epoch)
recoverOwnership keys peer root code = do
    recovered <- recoverBookKeys keys root peer code
    case recovered of
        Left e -> pure (Left (PeerStore e))
        Right () -> do
            opened <- openBook keys peer (declaredUser "owner") root
            case opened of
                Left e -> pure (Left (PeerStore e))
                Right session -> case openedRepository session of
                    Nothing -> pure (Left PeerNoBook)
                    Just (Id repository) -> do
                        rootSeed <- readKey keys repository peer RootKey
                        public <- ownPublicKeys keys repository peer
                        case (rootSeed, public, membershipOrganization (membershipOf session)) of
                            (Right (Just seed), Just (signing, exchange), Just org) ->
                                case Ed.secretKey (BA.convert seed :: ByteString) of
                                    CryptoFailed _ -> pure (Left PeerKeyUnavailable)
                                    CryptoPassed secret -> do
                                        let
                                            signature =
                                                BA.convert
                                                    ( Ed.sign
                                                        secret
                                                        (Ed.toPublic secret)
                                                        ( ownerRecoveryMessage
                                                            org
                                                            (membershipEpoch (membershipOf session))
                                                            (Id peer)
                                                            signing
                                                            exchange
                                                        )
                                                    )
                                        recorded <-
                                            useCase
                                                session
                                                ( \env state ->
                                                    recoverOwner
                                                        env
                                                        state
                                                        (RecoverOwnerRequest (Id peer) signing exchange signature)
                                                )
                                        case recorded of
                                            Left e -> pure (Left e)
                                            Right (session', _) -> do
                                                rotated <- rotateWithDistribution session' code
                                                pure
                                                    ( membershipEpoch (membershipOf session')
                                                        <$ rotated
                                                    )
                            _ -> pure (Left PeerNoOrganization)
