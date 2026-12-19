{- | Membership（組織と端末。設計書 6.22、FR-MEM-*）。

組織（Organization）は鍵と構成員の単位、端末（Peer）は OWL が動作する個々の端末である。
どちらも納税者・帳簿・利用者（Actor）とは別の概念とする。

Epoch は構成員の世代で、組織の作成時は 1。端末の追加・失効・権限の変更は、
その変更を記録した Tx の次の Epoch から効く（変更の Tx 自体は変更前の Epoch で作る）。
Tx の正当性は「Tx を作った時点の Epoch で、その端末が有効だったか」で判定するので、
失効前に正当に作られて遅れて届いた記録は拒否しない（FR-MEM-003）。

招待の秘密そのものはイベントに含めず、ハッシュだけを記録する（6.22.5）。
秘密の照合は 'AddPeer' の判断の中で行い、秘密は Tx に残らない。
-}
module Domain.Membership
    ( Organization
    , OrganizationId
    , PeerId
    , InviteId
    , MemberSigningKey
    , mkMemberSigningKey
    , memberSigningKeyBytes
    , MemberExchangeKey
    , mkMemberExchangeKey
    , memberExchangeKeyBytes
    , OrganizationRootKey
    , mkOrganizationRootKey
    , organizationRootKeyBytes
    , InvitationSecret
    , mkInvitationSecret
    , invitationSecretBytes
    , hashInvitationSecret
    , MemberRole (..)
    , Permission (..)
    , rolePermissions
    , Member
    , memberPeer
    , memberSigningKey
    , memberExchangeKey
    , memberGrantedAt
    , memberRevokedAt
    , memberRole
    , memberPermissions
    , mkMemberSegment
    , membershipFromSegments
    , Invite
    , inviteIdOf
    , inviteInviter
    , inviteExpiresAt
    , inviteOutcome
    , InviteOutcome (..)
    , MembershipState
    , emptyMembership
    , membershipOrganization
    , membershipRootKey
    , membershipEpoch
    , advanceEpoch
    , membershipDataKeyVersion
    , findAllMembers
    , currentMember
    , validAt
    , hasPermissionAt
    , findInvite
    , MembershipContext (..)
    , MembershipCommand (..)
    , MembershipEvent (..)
    , MembershipError (..)
    , decide
    , applyEvent
    , ownerRecoveryMessage
    , verifyOwnerRecovery
    , OrganizationFounder (..)
    , maxInvitationFailures
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Foldable (find)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Word (Word32)
import GHC.Generics (Generic)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose), sha256)
import Domain.Shared.Epoch (Epoch (..), nextEpoch)
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Shared.Reason (Reason, mkReason)
import Domain.Shared.Validation (check, toEither)


type OrganizationId = Id 'KOrganization


type PeerId = Id 'KPeer


type InviteId = Id 'KInvitation


-- | 端末の署名公開鍵（Ed25519、32 バイト）。
newtype MemberSigningKey = MemberSigningKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkMemberSigningKey :: ByteString -> Maybe MemberSigningKey
mkMemberSigningKey raw
    | BS.length raw == 32 = Just (MemberSigningKey raw)
    | otherwise = Nothing


memberSigningKeyBytes :: MemberSigningKey -> ByteString
memberSigningKeyBytes (MemberSigningKey raw) = raw


-- | 端末の鍵交換公開鍵（X25519、32 バイト）。包装された鍵の受け取りに使う。
newtype MemberExchangeKey = MemberExchangeKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkMemberExchangeKey :: ByteString -> Maybe MemberExchangeKey
mkMemberExchangeKey raw
    | BS.length raw == 32 = Just (MemberExchangeKey raw)
    | otherwise = Nothing


memberExchangeKeyBytes :: MemberExchangeKey -> ByteString
memberExchangeKeyBytes (MemberExchangeKey raw) = raw


-- | Organization Root 公開鍵（Ed25519、32 バイト）。Owner の復旧（9.8.5）の検証に使う。
newtype OrganizationRootKey = OrganizationRootKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkOrganizationRootKey :: ByteString -> Maybe OrganizationRootKey
mkOrganizationRootKey raw
    | BS.length raw == 32 = Just (OrganizationRootKey raw)
    | otherwise = Nothing


organizationRootKeyBytes :: OrganizationRootKey -> ByteString
organizationRootKeyBytes (OrganizationRootKey raw) = raw


-- | 招待の秘密（256 ビット。9.10.3）。記録するのはハッシュだけで、秘密は Tx に残さない。
newtype InvitationSecret = InvitationSecret ByteString
    deriving stock (Data, Eq, Generic, Ord)


instance Show InvitationSecret where show _ = "<招待の秘密>"


mkInvitationSecret :: ByteString -> Maybe InvitationSecret
mkInvitationSecret raw
    | BS.length raw == 32 = Just (InvitationSecret raw)
    | otherwise = Nothing


invitationSecretBytes :: InvitationSecret -> ByteString
invitationSecretBytes (InvitationSecret raw) = raw


-- | 招待の秘密のハッシュ。前置きで他の用途のハッシュと分ける。
hashInvitationSecret :: InvitationSecret -> Digest 'PeerInvitationPurpose
hashInvitationSecret (InvitationSecret raw) = sha256 ("owl/peer-invitation/1" <> raw)


data MemberRole = Owner | Bookkeeper | Viewer
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data Permission = WriteAccounting | ManageMembership | RetrieveEvidence
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 役割ごとの権限（FR-MEM-002：必要最小限）。
rolePermissions :: MemberRole -> Set Permission
rolePermissions = \case
    Owner -> Set.fromList [WriteAccounting, ManageMembership, RetrieveEvidence]
    Bookkeeper -> Set.fromList [WriteAccounting, RetrieveEvidence]
    Viewer -> Set.fromList [RetrieveEvidence]


-- | 構成員の一つの登録期間。失効した端末が新しい鍵で戻ると、別の登録期間が増える（MB3）。
data Member = Member {
    memberPeer :: PeerId
    , memberSigningKey :: MemberSigningKey
    , memberExchangeKey :: MemberExchangeKey
    , memberGrantedAt :: Epoch
    , memberRevokedAt :: Maybe (Epoch, Reason)
    , memberRoles :: Map Epoch MemberRole
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 登録期間を作る（構成員の一覧から状態を組み立てるときに使う）。
mkMemberSegment
    :: PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> MemberRole
    -> Epoch
    -> Maybe Epoch
    -> Member
mkMemberSegment peer signing exchange role granted revoked =
    Member
        peer
        signing
        exchange
        granted
        ((,recoveryReason) <$> revoked)
        (Map.singleton granted role)
    where
        recoveryReason = either (error "失効の理由") id (mkReason "失効")


-- | 現在（最新の登録期間で失効していない）役割。'validAt' で得た構成員では、その Epoch の役割。
memberRole :: Member -> MemberRole
memberRole = snd . Map.findMax . memberRoles


memberPermissions :: Member -> Set Permission
memberPermissions = rolePermissions . memberRole


-- | その Epoch で効いている役割。登録前・失効後は 'Nothing'。
roleAt :: Epoch -> Member -> Maybe MemberRole
roleAt epoch member
    | memberGrantedAt member <= epoch
    , maybe True ((epoch <) . fst) (memberRevokedAt member) =
        snd <$> Map.lookupLE epoch (memberRoles member)
    | otherwise = Nothing


data InviteOutcome
    = -- | 未使用。失敗した試行の回数を持つ
      InvitePending Int
    | -- | 使用済み（登録された端末）
      InviteUsed PeerId
    | -- | 失敗の上限に達して無効
      InviteInvalidated
    deriving stock (Data, Eq, Generic, Show)


data Invite = Invite {
    inviteIdOf :: InviteId
    , inviteInviter :: PeerId
    , inviteExpiresAt :: UTCTime
    , inviteSecretHash :: Digest 'PeerInvitationPurpose
    , inviteOutcome :: InviteOutcome
    }
    deriving stock (Data, Eq, Generic, Show)


data Organization = Organization {
    organizationId :: OrganizationId
    , organizationRoot :: OrganizationRootKey
    , organizationEpoch :: Epoch
    , organizationMembers :: Map PeerId [Member]
    , organizationInvites :: Map InviteId Invite
    , organizationDataKeyVersion :: Word32
    }
    deriving stock (Data, Eq, Generic, Show)


newtype MembershipState = MembershipState {membershipOrg :: Maybe Organization}
    deriving stock (Data, Eq, Generic, Show)


emptyMembership :: MembershipState
emptyMembership = MembershipState Nothing


{- | 構成員の一覧から状態を組み立てる。Root 鍵は含まないので、復旧の検証には使えない。
ペアリングで受け取った一覧から、包装した端末の権限と署名を確かめるためだけに使う。
-}
membershipFromSegments
    :: OrganizationId -> OrganizationRootKey -> Epoch -> Word32 -> [Member] -> MembershipState
membershipFromSegments org root epoch version members =
    MembershipState
        ( Just
            Organization {
                organizationId = org
                , organizationRoot = root
                , organizationEpoch = epoch
                , organizationMembers =
                    Map.fromListWith (\new old -> old <> new) [(memberPeer m, [m]) | m <- members]
                , organizationInvites = Map.empty
                , organizationDataKeyVersion = version
                }
        )


membershipOrganization :: MembershipState -> Maybe OrganizationId
membershipOrganization = fmap organizationId . membershipOrg


membershipRootKey :: MembershipState -> Maybe OrganizationRootKey
membershipRootKey = fmap organizationRoot . membershipOrg


-- | 現在の Epoch。組織がまだなければ、既存の帳簿の Tx と同じ 1。
membershipEpoch :: MembershipState -> Epoch
membershipEpoch = maybe (Epoch 1) organizationEpoch . membershipOrg


{- | Epoch を一つ進める。利用者の登録簿（6.25）の変更のように、Membership 自体は
変わらないが構成の版が進むときに使う（同じ Epoch を共有する）。
-}
advanceEpoch :: MembershipState -> MembershipState
advanceEpoch state = MembershipState (advance <$> membershipOrg state)
    where
        advance org = org {organizationEpoch = nextEpoch (organizationEpoch org)}


-- | データ暗号化鍵の現在の版（失効・鍵の更新で増える。9.8.4）。
membershipDataKeyVersion :: MembershipState -> Word32
membershipDataKeyVersion = maybe 1 organizationDataKeyVersion . membershipOrg


-- | すべての登録期間（失効済みを含む。端末 ID・登録 Epoch の順）。
findAllMembers :: MembershipState -> [Member]
findAllMembers = maybe [] (concatMap snd . Map.toAscList . organizationMembers) . membershipOrg


-- | 現在有効な構成員（失効していない最新の登録期間）。
currentMember :: PeerId -> MembershipState -> Maybe Member
currentMember peer state =
    find (isNothing . memberRevokedAt) (segmentsOf peer state)


segmentsOf :: PeerId -> MembershipState -> [Member]
segmentsOf peer = maybe [] (Map.findWithDefault [] peer . organizationMembers) . membershipOrg


{- | その Epoch で有効だった構成員（6.22.2）。役割はその Epoch のものに寄せて返す。
失効の Epoch より前の Tx は有効、失効の Epoch 以降は無効。
-}
validAt :: PeerId -> Epoch -> MembershipState -> Maybe Member
validAt peer epoch state = do
    member <- find (isJust . roleAt epoch) (segmentsOf peer state)
    role <- roleAt epoch member
    pure member {memberRoles = Map.singleton epoch role}


hasPermissionAt :: PeerId -> Permission -> Epoch -> MembershipState -> Bool
hasPermissionAt peer permission epoch state =
    maybe False (Set.member permission . memberPermissions) (validAt peer epoch state)


findInvite :: InviteId -> MembershipState -> Maybe Invite
findInvite invite = (Map.lookup invite . organizationInvites) <=< membershipOrg
    where
        (<=<) f g x = g x >>= f


-- | 組織を作る最初の端末（公開鍵だけを持つ）。
data OrganizationFounder = OrganizationFounder {
    founderPeer :: PeerId
    , founderRootKey :: OrganizationRootKey
    , founderSigningKey :: MemberSigningKey
    , founderExchangeKey :: MemberExchangeKey
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 判断の文脈：操作する端末・現在時刻・分岐しているか（MB4）。
data MembershipContext = MembershipContext {
    contextActor :: PeerId
    , contextNow :: UTCTime
    , contextDiverged :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data MembershipCommand
    = CreateOrganization OrganizationId OrganizationRootKey PeerId MemberSigningKey MemberExchangeKey
    | InvitePeer InviteId UTCTime (Digest 'PeerInvitationPurpose)
    | RecordInvitationFailure InviteId
    | AddPeer InviteId InvitationSecret PeerId MemberSigningKey MemberExchangeKey MemberRole
    | ChangePeerRole PeerId MemberRole
    | -- | 失効と同時に作るデータ暗号化鍵の新しい版（9.8.4）
      RevokePeer PeerId Reason Word32
    | -- | 鍵の更新の記録（新しい版は現在の次の版）
      RecordDataKeyRotation Word32
    | -- | Organization Root 鍵の署名による新しい Owner の登録（9.8.5）
      RecoverOwner PeerId MemberSigningKey MemberExchangeKey ByteString
    deriving stock (Data, Eq, Generic, Show)


data MembershipEvent
    = OrganizationCreated OrganizationId OrganizationRootKey PeerId MemberSigningKey MemberExchangeKey
    | PeerInvited InviteId PeerId UTCTime (Digest 'PeerInvitationPurpose)
    | PeerInvitationFailed InviteId
    | PeerAdded InviteId PeerId MemberSigningKey MemberExchangeKey MemberRole
    | PeerRoleChanged PeerId MemberRole
    | PeerRevoked PeerId Reason
    | DataKeyRotated Word32
    | OwnerRecovered PeerId MemberSigningKey MemberExchangeKey ByteString
    deriving stock (Data, Eq, Generic, Show)


data MembershipError
    = OrganizationAlreadyCreated
    | OrganizationNotCreated
    | -- | 操作する端末が構成員でない、または失効している
      ActorNotMember PeerId
    | -- | ManageMembership を持たない（MB2）
      ActorCannotManageMembership PeerId
    | -- | 分岐中の構成員の変更（MB4）
      MembershipDiverged
    | DuplicateInviteId InviteId
    | InviteNotFound InviteId
    | InviteAlreadyUsed InviteId
    | InviteInvalidatedError InviteId
    | InviteExpired InviteId
    | InvitationSecretMismatch InviteId
    | InviteExpiryInvalid InviteId
    | PeerAlreadyRegistered PeerId
    | PeerNotMember PeerId
    | -- | 以前に使われた鍵の再利用（MB3）
      PeerKeyReused PeerId
    | -- | 最後の Owner は失効・降格できない（MB1）
      LastOwner PeerId
    | RoleUnchanged PeerId
    | DataKeyVersionInvalid Word32
    | RecoverySignatureInvalid
    deriving stock (Data, Eq, Generic, Show)


-- | 招待の失敗の上限（9.10.3）。達したら招待は無効になる。
maxInvitationFailures :: Int
maxInvitationFailures = 5


decide
    :: MembershipContext
    -> MembershipCommand
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
decide context command state = case command of
    CreateOrganization org root peer signing exchange ->
        toEither $
            check (isNothing (membershipOrg state)) OrganizationAlreadyCreated
                *> check (contextActor context == peer) (ActorNotMember (contextActor context))
                *> pure [OrganizationCreated org root peer signing exchange]
    _ -> case membershipOrg state of
        Nothing -> Left [OrganizationNotCreated]
        Just org -> decideInOrganization context command state org


decideInOrganization
    :: MembershipContext
    -> MembershipCommand
    -> MembershipState
    -> Organization
    -> Either [MembershipError] [MembershipEvent]
decideInOrganization context command state org = case command of
    CreateOrganization {} -> Left [OrganizationAlreadyCreated]
    InvitePeer invite expires secretHash ->
        toEither $
            manager
                *> check (not (contextDiverged context)) MembershipDiverged
                *> check (Map.notMember invite (organizationInvites org)) (DuplicateInviteId invite)
                *> check
                    (contextNow context < expires && expires <= addUTCTime (24 * 3600) (contextNow context))
                    (InviteExpiryInvalid invite)
                *> pure [PeerInvited invite (contextActor context) expires secretHash]
    RecordInvitationFailure invite ->
        toEither $
            manager
                *> check (isJust pendingInvite) (inviteProblem invite)
                *> pure [PeerInvitationFailed invite]
        where
            pendingInvite = case findInvite invite state of
                Just found | InvitePending _ <- inviteOutcome found -> Just found
                _ -> Nothing
    AddPeer invite secret peer signing exchange role ->
        toEither $
            manager
                *> check (not (contextDiverged context)) MembershipDiverged
                *> check (isJust usableInvite) (inviteProblem invite)
                *> check
                    (maybe False ((hashInvitationSecret secret ==) . inviteSecretHash) usableInvite)
                    (InvitationSecretMismatch invite)
                *> check (isNothing (currentMember peer state)) (PeerAlreadyRegistered peer)
                *> check (not (keyReused signing exchange)) (PeerKeyReused peer)
                *> pure [PeerAdded invite peer signing exchange role]
        where
            usableInvite = case findInvite invite state of
                Just found
                    | InvitePending _ <- inviteOutcome found
                    , contextNow context < inviteExpiresAt found ->
                        Just found
                _ -> Nothing
    ChangePeerRole peer role ->
        toEither $
            manager
                *> check (not (contextDiverged context)) MembershipDiverged
                *> check (isJust target) (PeerNotMember peer)
                *> check (maybe False ((role /=) . memberRole) target) (RoleUnchanged peer)
                *> check (not (demotesLastOwner peer role)) (LastOwner peer)
                *> pure [PeerRoleChanged peer role]
        where
            target = currentMember peer state
    RevokePeer peer reason version ->
        toEither $
            manager
                *> check (not (contextDiverged context)) MembershipDiverged
                *> check (isJust (currentMember peer state)) (PeerNotMember peer)
                *> check (not (revokesLastOwner peer)) (LastOwner peer)
                *> check
                    (version == organizationDataKeyVersion org + 1)
                    (DataKeyVersionInvalid version)
                *> pure [PeerRevoked peer reason, DataKeyRotated version]
    RecordDataKeyRotation version ->
        toEither $
            check (isJust (currentMember (contextActor context) state)) (ActorNotMember (contextActor context))
                *> check (not (contextDiverged context)) MembershipDiverged
                *> check
                    (version == organizationDataKeyVersion org + 1)
                    (DataKeyVersionInvalid version)
                *> pure [DataKeyRotated version]
    RecoverOwner peer signing exchange signature ->
        toEither $
            check (not (contextDiverged context)) MembershipDiverged
                *> check (isNothing (currentMember peer state)) (PeerAlreadyRegistered peer)
                *> check (not (keyReused signing exchange)) (PeerKeyReused peer)
                *> check
                    (verifyRecovery org peer signing exchange signature)
                    RecoverySignatureInvalid
                *> pure [OwnerRecovered peer signing exchange signature]
    where
        manager =
            check (isJust (currentMember (contextActor context) state)) (ActorNotMember (contextActor context))
                *> check
                    (hasPermissionAt (contextActor context) ManageMembership (organizationEpoch org) state)
                    (ActorCannotManageMembership (contextActor context))
        inviteProblem invite = case findInvite invite state of
            Nothing -> InviteNotFound invite
            Just found -> case inviteOutcome found of
                InviteUsed _ -> InviteAlreadyUsed invite
                InviteInvalidated -> InviteInvalidatedError invite
                InvitePending _
                    | contextNow context >= inviteExpiresAt found -> InviteExpired invite
                    | otherwise -> InviteNotFound invite
        keyReused signing exchange =
            any
                ( \member ->
                    memberSigningKey member == signing || memberExchangeKey member == exchange
                )
                (findAllMembers state)
        activeOwners =
            [ memberPeer member
            | member <- findAllMembers state
            , isNothing (memberRevokedAt member)
            , memberRole member == Owner
            ]
        demotesLastOwner peer role =
            role /= Owner && activeOwners == [peer]
        revokesLastOwner peer = activeOwners == [peer]


-- | Owner の復旧で Organization Root 鍵が署名する内容（組織・端末・鍵・現在の Epoch）。
ownerRecoveryMessage
    :: OrganizationId -> Epoch -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString
ownerRecoveryMessage (Id org) (Epoch epoch) (Id peer) signing exchange =
    BS.concat
        [ "owl/owner-recovery/1"
        , uuidBytes org
        , epochBytes
        , uuidBytes peer
        , memberSigningKeyBytes signing
        , memberExchangeKeyBytes exchange
        ]
    where
        uuidBytes = LBS.toStrict . UUID.toByteString
        epochBytes = BS.pack [fromIntegral (epoch `div` (256 ^ n)) | n <- [7, 6 .. 0 :: Int]]


-- | 状態の組織・Epoch に対して Owner 復旧の署名を確かめる（再生時の検証にも使う）。
verifyOwnerRecovery
    :: MembershipState -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString -> Bool
verifyOwnerRecovery state peer signing exchange signature =
    maybe False (\org -> verifyRecovery org peer signing exchange signature) (membershipOrg state)


verifyRecovery
    :: Organization -> PeerId -> MemberSigningKey -> MemberExchangeKey -> ByteString -> Bool
verifyRecovery org peer signing exchange signature =
    case ( Ed.publicKey (organizationRootKeyBytes (organizationRoot org))
         , Ed.signature signature
         ) of
        (CryptoPassed public, CryptoPassed proof) ->
            Ed.verify
                public
                ( ownerRecoveryMessage
                    (organizationId org)
                    (organizationEpoch org)
                    peer
                    signing
                    exchange
                )
                proof
        _ -> False


applyEvent :: MembershipState -> MembershipEvent -> MembershipState
applyEvent state = \case
    OrganizationCreated org root peer signing exchange ->
        MembershipState
            ( Just
                Organization {
                    organizationId = org
                    , organizationRoot = root
                    , organizationEpoch = Epoch 1
                    , organizationMembers =
                        Map.singleton peer [newMember peer signing exchange Owner (Epoch 1)]
                    , organizationInvites = Map.empty
                    , organizationDataKeyVersion = 1
                    }
            )
    PeerInvited invite inviter expires secretHash ->
        overOrg
            ( \org ->
                org {
                    organizationInvites =
                        Map.insert
                            invite
                            (Invite invite inviter expires secretHash (InvitePending 0))
                            (organizationInvites org)
                    }
            )
    PeerInvitationFailed invite ->
        overOrg (adjustInvite invite failInvite)
    PeerAdded invite peer signing exchange role ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        Map.insertWith
                            (\new old -> old <> new)
                            peer
                            [newMember peer signing exchange role epoch]
                            (organizationMembers org)
                    , organizationInvites =
                        Map.adjust
                            (\found -> found {inviteOutcome = InviteUsed peer})
                            invite
                            (organizationInvites org)
                    }
    PeerRoleChanged peer role ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        adjustCurrent
                            peer
                            (\member -> member {memberRoles = Map.insert epoch role (memberRoles member)})
                            (organizationMembers org)
                    }
    PeerRevoked peer reason ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        adjustCurrent
                            peer
                            (\member -> member {memberRevokedAt = Just (epoch, reason)})
                            (organizationMembers org)
                    }
    DataKeyRotated version ->
        overOrg (\org -> org {organizationDataKeyVersion = version})
    OwnerRecovered peer signing exchange _signature ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
                -- 復旧は、失われた端末が後から現れても受け入れないよう、既存の構成員をすべて失効させる
                revokeAll =
                    Map.map
                        ( map
                            ( \member ->
                                if isNothing (memberRevokedAt member)
                                    then member {memberRevokedAt = Just (epoch, recoveryReason)}
                                    else member
                            )
                        )
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        Map.insertWith
                            (\new old -> old <> new)
                            peer
                            [newMember peer signing exchange Owner epoch]
                            (revokeAll (organizationMembers org))
                    }
    where
        overOrg change = MembershipState (change <$> membershipOrg state)
        adjustInvite invite change org =
            org {organizationInvites = Map.adjust change invite (organizationInvites org)}
        failInvite found = case inviteOutcome found of
            InvitePending failures
                | failures + 1 >= maxInvitationFailures ->
                    found {inviteOutcome = InviteInvalidated}
                | otherwise -> found {inviteOutcome = InvitePending (failures + 1)}
            _ -> found
        adjustCurrent peer change =
            Map.adjust
                (map (\member -> if isNothing (memberRevokedAt member) then change member else member))
                peer
        recoveryReason = either (error "復旧の理由") id (mkReason "復旧による失効")


newMember :: PeerId -> MemberSigningKey -> MemberExchangeKey -> MemberRole -> Epoch -> Member
newMember peer signing exchange role epoch =
    Member peer signing exchange epoch Nothing (Map.singleton epoch role)
