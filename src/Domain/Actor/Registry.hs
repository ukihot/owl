{- | 利用者の登録簿（設計書 6.25.1、FR-ACT-*）。

組織ごとの集約 'ActorRegistry' と、その子（利用者・パスキー・招待・セッション）。
構成子は公開せず、状態は 'applyEvent' でだけ変わる。変更は Tx の Epoch の次の Epoch から効き、
権限の判定は Tx の Epoch の構成で行う（AU4：停止の前の Epoch で作られた Tx は受け入れる）。

パスキーの暗号の検証はここでは行わない。公開鍵・credential ID・証拠のバイト列は、意味を解釈しない値として持つ。
-}
module Domain.Actor.Registry
    ( -- * 識別子と値
      OrganizationId
    , PeerId
    , ActorId
    , SessionId
    , InvitationId
    , CredentialId
    , mkCredentialId
    , credentialIdBytes
    , PasskeyPublicKey
    , mkPasskeyPublicKey
    , passkeyPublicKeyBytes
    , PasskeyEvidence (..)
    , InvitationSecret
    , mkInvitationSecret
    , invitationSecretBytes
    , hashInvitationSecret
    , ActorRole (..)
    , ApprovalPolicy (..)
    , InvitationTarget (..)
    , NewCredential (..)
    , Revocation (..)
    , SessionTerms (..)
    , SessionStart (..)
    , BookId

      -- * 失敗
    , ActorError (..)
    , ApprovalFlaw (..)
    , SessionFlaw (..)
    , InvitationFlaw (..)

      -- * 集約
    , ActorRegistry
    , emptyRegistry
    , registryOrganization
    , Actor
    , actorId
    , actorName
    , actorRegisteredAt
    , actorRetirement
    , ActorCredential
    , credentialId
    , credentialKey
    , credentialLabel
    , credentialAddedAt
    , credentialRevocation
    , ActorInvitation
    , invitationTarget
    , invitationSecretHash
    , invitationExpiresAt
    , isInvitationConsumed
    , ActorSession
    , sessionStart
    , isSessionEnded

      -- * 照会（状態の中の検索）
    , findActor
    , findAllActors
    , findCredentials
    , findCredentialOwner
    , findInvitation
    , findAllInvitations
    , findSession
    , policyAt
    , roleAt
    , isActorActiveAt
    , isCredentialActiveAt
    , activeCredentialsAt
    , hasCredentialedOwnerAt

      -- * イベント
    , ActorEvent (..)
    , applyEvent
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Domain.Shared.Digest (Digest, HashPurpose (..), sha256)
import Domain.Shared.Epoch (Epoch, genesisEpoch, nextEpoch)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Reason (Reason)


type OrganizationId = Id 'KOrganization


type PeerId = Id 'KPeer


type ActorId = Id 'KActor


type SessionId = Id 'KSession


type InvitationId = Id 'KInvitation


type BookId = Id 'KBook


-- | 認証器が返した credential ID（不透明なバイト列。1〜1023 バイト、WebAuthn の上限）。
newtype CredentialId = CredentialId ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkCredentialId :: ByteString -> Maybe CredentialId
mkCredentialId raw
    | not (BS.null raw) && BS.length raw <= 1023 = Just (CredentialId raw)
    | otherwise = Nothing


credentialIdBytes :: CredentialId -> ByteString
credentialIdBytes (CredentialId b) = b


-- | P-256 の公開鍵（非圧縮の SEC1：0x04 ‖ X ‖ Y の 65 バイト）。曲線上の点かどうかは基盤が検証する。
newtype PasskeyPublicKey = PasskeyPublicKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkPasskeyPublicKey :: ByteString -> Maybe PasskeyPublicKey
mkPasskeyPublicKey raw = case BS.uncons raw of
    Just (0x04, _) | BS.length raw == 65 -> Just (PasskeyPublicKey raw)
    _ -> Nothing


passkeyPublicKeyBytes :: PasskeyPublicKey -> ByteString
passkeyPublicKeyBytes (PasskeyPublicKey b) = b


-- | 記録に残すパスキーの署名の証拠（生のバイト列）。ドメインは解釈せず、他の端末での検証のために持つ。
data PasskeyEvidence = PasskeyEvidence {
    evidenceCredential :: CredentialId
    , evidenceAuthenticatorData :: ByteString
    , evidenceClientData :: ByteString
    , evidenceSignature :: ByteString
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 招待の秘密（16 バイト以上）。記録するのはハッシュだけで、参加の Tx で初めて秘密を明かす。
newtype InvitationSecret = InvitationSecret ByteString
    deriving stock (Data, Eq, Generic, Show)


mkInvitationSecret :: ByteString -> Maybe InvitationSecret
mkInvitationSecret raw
    | BS.length raw >= 16 = Just (InvitationSecret raw)
    | otherwise = Nothing


invitationSecretBytes :: InvitationSecret -> ByteString
invitationSecretBytes (InvitationSecret b) = b


-- | 招待の秘密のハッシュ。前置きで他の用途のハッシュと分ける。
hashInvitationSecret :: InvitationSecret -> Digest 'InvitationPurpose
hashInvitationSecret (InvitationSecret b) = sha256 ("owl/actor-invitation/1" <> b)


data ActorRole = Owner | Member
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data ApprovalPolicy = ApprovalOptional | ApprovalRequired
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data InvitationTarget
    = -- | 新しい利用者として参加する（表示名と役割は招待した Owner が決める）
      NewActor Text ActorRole
    | -- | 既存の利用者がパスキーを足す
      ExistingActor ActorId
    deriving stock (Data, Eq, Generic, Show)


data NewCredential = NewCredential {
    newCredentialId :: CredentialId
    , newCredentialKey :: PasskeyPublicKey
    , newCredentialLabel :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data Revocation
    = RevokedFor Reason
    | -- | 復旧（RecoverOwner）による初期化（AU7）
      ResetByRecovery
    deriving stock (Data, Eq, Generic, Show)


-- | サインインで始まるセッションの条件。'sessionDigest' の対象（証拠を含まない）。
data SessionTerms = SessionTerms {
    termsSession :: SessionId
    , termsActor :: ActorId
    , termsBook :: BookId
    , termsPeer :: PeerId
    , termsStartedAt :: UTCTime
    , termsExpiresAt :: UTCTime
    , termsEpoch :: Epoch
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 'ActorSignedIn' が記録する、セッションの条件とパスキーの証拠。
data SessionStart = SessionStart {
    sessionTerms :: SessionTerms
    , sessionEvidence :: PasskeyEvidence
    }
    deriving stock (Data, Eq, Generic, Show)


-- 失敗（付録 D の E-ACT）-------------------------------------------------------

data ApprovalFlaw
    = -- | 別の組織の RP ID で作られた
      OtherOrganization
    | -- | チャレンジが、この記録のものではない（AU3）
      OtherChallenge
    | -- | 利用者の確認（UV）がない
      UserNotVerified
    | -- | 署名を検証した公開鍵が、登録した公開鍵と違う
      KeyMismatch
    | -- | 別の Epoch で検証した承認
      OtherEpoch
    | -- | 主体と違う利用者の承認
      OtherActor
    | -- | 署名・client data・RP ID の検証に失敗した
      SignatureInvalid
    deriving stock (Data, Eq, Generic, Show)


data SessionFlaw
    = SessionUnknown
    | SessionOtherActor
    | SessionOtherPeer
    | SessionEnded
    | SessionOutsidePeriod
    | -- | 期限が開始の前か、開始から 12 時間を超える
      SessionPeriodInvalid
    | -- | セッションの条件（端末・帳簿・Epoch・開始）が、記録する Tx と合わない
      SessionTermsMismatch
    deriving stock (Data, Eq, Generic, Show)


data InvitationFlaw
    = InvitationUnknown
    | InvitationConsumed
    | InvitationExpired
    | SecretMismatch
    | -- | 参加する側が招待の対象・役割を変えた
      TargetMismatch
    | -- | 期限が発行の前か、発行から 24 時間を超える
      InvitationPeriodInvalid
    deriving stock (Data, Eq, Generic, Show)


data ActorError
    = -- | E-ACT-001（AU5）
      ApprovalMissing
    | -- | E-ACT-003（AU3）
      ApprovalInvalid ApprovalFlaw
    | -- | E-ACT-004（AU4）
      UnknownActor ActorId
    | RetiredActor ActorId
    | -- | E-ACT-005（AU4）
      UnknownCredential CredentialId
    | RevokedCredential CredentialId
    | -- | E-ACT-006（AU5）
      ApproverNotPermitted ActorId
    | -- | E-ACT-007（AU1, AU2）
      LastOwnerCredential
    | -- | E-ACT-008（AU8）
      AlreadyRetired ActorId
    | AlreadyRevoked CredentialId
    | -- | E-ACT-009（AU10）
      SessionInvalid SessionFlaw
    | -- | E-ACT-010（AU9）
      InvitationInvalid InvitationFlaw
    | -- | E-ACT-011（AU12）
      CredentialProofInvalid CredentialId
    | -- | E-ACT-012（AU13）
      CredentialAdditionNotAuthorized ActorId
    | -- | E-ACT-013（AU7）
      RecoveryNotAuthorized
    | -- | E-ACT-014
      ActorAlreadyRegistered ActorId
    | CredentialAlreadyRegistered CredentialId
    | SessionAlreadyStarted SessionId
    | InvitationAlreadyIssued InvitationId
    | -- | E-ACT-015
      EmptyActorName
    | EmptyCredentialLabel
    deriving stock (Data, Eq, Generic, Show)


-- 集約 ------------------------------------------------------------------------

data Actor = Actor {
    actorId :: ActorId
    , actorName :: Text
    , roles :: Map Epoch ActorRole
    , credentials :: Map CredentialId ActorCredential
    , actorRegisteredAt :: Epoch
    , actorRetirement :: Maybe (Epoch, Reason)
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorCredential = ActorCredential {
    credentialId :: CredentialId
    , credentialKey :: PasskeyPublicKey
    , credentialLabel :: Text
    , credentialAddedAt :: Epoch
    , credentialRevocation :: Maybe (Epoch, Revocation)
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorInvitation = ActorInvitation {
    invitationTarget :: InvitationTarget
    , invitationSecretHash :: Digest 'InvitationPurpose
    , invitationExpiresAt :: UTCTime
    , isInvitationConsumed :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorSession = ActorSession {
    sessionStart :: SessionStart
    , isSessionEnded :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorRegistry = ActorRegistry {
    organization :: OrganizationId
    , policies :: Map Epoch ApprovalPolicy
    , actors :: Map ActorId Actor
    , credentialOwners :: Map CredentialId ActorId
    , invitations :: Map InvitationId ActorInvitation
    , sessions :: Map SessionId ActorSession
    }
    deriving stock (Data, Eq, Generic, Show)


registryOrganization :: ActorRegistry -> OrganizationId
registryOrganization = organization


-- | 組織を作った時点の登録簿。利用者はおらず、方針は 'ApprovalOptional'。
emptyRegistry :: OrganizationId -> ActorRegistry
emptyRegistry org =
    ActorRegistry
        org
        (Map.singleton genesisEpoch ApprovalOptional)
        Map.empty
        Map.empty
        Map.empty
        Map.empty


-- 照会 ------------------------------------------------------------------------

findActor :: ActorId -> ActorRegistry -> Maybe Actor
findActor a = Map.lookup a . actors


findAllActors :: ActorRegistry -> [Actor]
findAllActors = Map.elems . actors


-- | 利用者のすべてのパスキー（停止したものを含む）。
findCredentials :: Actor -> [ActorCredential]
findCredentials = Map.elems . credentials


findCredentialOwner :: CredentialId -> ActorRegistry -> Maybe (Actor, ActorCredential)
findCredentialOwner c reg = do
    owner <- Map.lookup c (credentialOwners reg) >>= (`findActor` reg)
    cred <- Map.lookup c (credentials owner)
    pure (owner, cred)


findInvitation :: InvitationId -> ActorRegistry -> Maybe ActorInvitation
findInvitation i = Map.lookup i . invitations


-- | すべての招待（ID 順）。
findAllInvitations :: ActorRegistry -> [(InvitationId, ActorInvitation)]
findAllInvitations = Map.toList . invitations


findSession :: SessionId -> ActorRegistry -> Maybe ActorSession
findSession s = Map.lookup s . sessions


-- | その Epoch で効いている方針。
policyAt :: Epoch -> ActorRegistry -> ApprovalPolicy
policyAt e = maybe ApprovalOptional snd . Map.lookupLE e . policies


-- | その Epoch での役割。まだ登録されていなければ 'Nothing'。
roleAt :: Epoch -> Actor -> Maybe ActorRole
roleAt e = fmap snd . Map.lookupLE e . roles


isActorActiveAt :: Epoch -> Actor -> Bool
isActorActiveAt e a = actorRegisteredAt a <= e && maybe True ((> e) . fst) (actorRetirement a)


isCredentialActiveAt :: Epoch -> ActorCredential -> Bool
isCredentialActiveAt e c = credentialAddedAt c <= e && maybe True ((> e) . fst) (credentialRevocation c)


-- | その Epoch で、有効な利用者の有効なパスキー。
activeCredentialsAt :: Epoch -> Actor -> [ActorCredential]
activeCredentialsAt e a
    | isActorActiveAt e a = filter (isCredentialActiveAt e) (Map.elems (credentials a))
    | otherwise = []


-- | その Epoch で、パスキーを持つ有効な Owner がいる（AU1・AU2）。
hasCredentialedOwnerAt :: Epoch -> ActorRegistry -> Bool
hasCredentialedOwnerAt e = any credentialedOwner . actors
    where
        credentialedOwner a = roleAt e a == Just Owner && not (null (activeCredentialsAt e a))


-- イベント --------------------------------------------------------------------

data ActorEvent
    = ActorRegistered ActorId Text ActorRole
    | ActorRoleChanged ActorId ActorRole
    | ActorRetired ActorId Reason
    | CredentialAdded ActorId NewCredential
    | CredentialRevoked ActorId CredentialId Reason
    | ApprovalPolicyChanged ApprovalPolicy
    | ActorCredentialsReset ActorId [CredentialId]
    | ActorInvited InvitationId InvitationTarget (Digest 'InvitationPurpose) UTCTime
    | ActorJoined InvitationId InvitationSecret
    | ActorSignedIn SessionStart
    | ActorSignedOut SessionId
    deriving stock (Data, Eq, Generic, Show)


{- | 検証済みのイベントを反映する（全域関数）。引数の Epoch はイベントを含む Tx の Epoch で、
変更は次の Epoch から効く。
-}
applyEvent :: Epoch -> ActorEvent -> ActorRegistry -> ActorRegistry
applyEvent txEpoch event reg = case event of
    ActorRegistered a name role ->
        reg {
            actors =
                Map.insert a (Actor a name (Map.singleton effective role) Map.empty effective Nothing) (actors reg)
            }
    ActorRoleChanged a role ->
        onActor a (\x -> x {roles = Map.insert effective role (roles x)})
    ActorRetired a why ->
        onActor a (\x -> x {actorRetirement = Just (effective, why)})
    CredentialAdded a new ->
        let
            cred =
                ActorCredential
                    (newCredentialId new)
                    (newCredentialKey new)
                    (newCredentialLabel new)
                    effective
                    Nothing
        in
            (onActor a (\x -> x {credentials = Map.insert (newCredentialId new) cred (credentials x)})) {
                credentialOwners = Map.insert (newCredentialId new) a (credentialOwners reg)
                }
    CredentialRevoked a c why ->
        onActor a (revoke (RevokedFor why) [c])
    ApprovalPolicyChanged p ->
        reg {policies = Map.insert effective p (policies reg)}
    ActorCredentialsReset a cs ->
        onActor a (revoke ResetByRecovery cs)
    ActorInvited i target digest expires ->
        reg {invitations = Map.insert i (ActorInvitation target digest expires False) (invitations reg)}
    ActorJoined i _ ->
        reg {invitations = Map.adjust (\x -> x {isInvitationConsumed = True}) i (invitations reg)}
    ActorSignedIn start ->
        reg {
            sessions = Map.insert (termsSession (sessionTerms start)) (ActorSession start False) (sessions reg)
            }
    ActorSignedOut s ->
        reg {sessions = Map.adjust (\x -> x {isSessionEnded = True}) s (sessions reg)}
    where
        effective = nextEpoch txEpoch
        onActor a f = reg {actors = Map.adjust f a (actors reg)}
        revoke how cs x = x {credentials = foldr (Map.adjust (stop how)) (credentials x) cs}
        stop how c
            | isNothing (credentialRevocation c) = c {credentialRevocation = Just (effective, how)}
            | otherwise = c
