{- | 本人確認の判定（設計書 6.25.2〜6.25.5、FR-ACT-003〜005・010）。

パスキーの署名の暗号の検証は基盤（'Infrastructure.Passkey'）が行い、その結果を 'PasskeyAssertion' という事実として渡す
（作れるのは基盤だけ。'Domain.Actor.Assertion'）。
ここでは、その事実を登録簿と照らして、誰の・どのパスキーの・どの記録に対する本人確認かを判定し、
操作に必要な権限があるかを決める。ハッシュの用途を型で分けるので、所有の証明・サインイン・承認を互いに流用できない（AU12）。
-}
module Domain.Actor.Approval
    ( -- * 基盤から受け取る事実
      PasskeyAssertion
    , assertedOrganization
    , assertedKey
    , assertedChallenge
    , assertedUserVerified
    , assertedEvidence
    , assertedCredential

      -- * 本人確認の検証
    , verifyAssertion
    , ApprovedBy
    , draftApproval
    , approvedIsVerified
    , approvedActor
    , approvedCredential
    , approvedRole
    , approvedEpoch
    , verifyApproval
    , sessionDigest
    , maxSessionLength

      -- * 記録の主体
    , ActorClaim (..)
    , ClaimStrength (..)
    , claimStrength
    , ClaimContext (..)
    , verifyClaim

      -- * 本人確認を求める操作
    , Operation (..)
    , requiredRoles
    , authorizeOperation
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Actor.Assertion
import Domain.Actor.Registry
import Domain.Shared.Digest (Digest, HashPurpose (..), frameFields, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Validation (check, failure, ok, toEither)


{- | 本人確認の事実を、その Epoch の登録簿と照らす（6.25.4）。
組織・チャレンジ・UV・利用者とパスキーの有効性・公開鍵の一致を、すべて確かめて失敗を集める。
-}
verifyAssertion
    :: ActorRegistry
    -> Epoch
    -> Digest p
    -> ActorId
    -> PasskeyAssertion p
    -> Either [ActorError] (Actor, ActorCredential)
verifyAssertion reg e expected a assertion =
    toEither $
        (\() () () found -> found)
            <$> check
                (assertedOrganization assertion == registryOrganization reg)
                (ApprovalInvalid OtherOrganization)
            <*> check (assertedChallenge assertion == expected) (ApprovalInvalid OtherChallenge)
            <*> check (assertedUserVerified assertion) (ApprovalInvalid UserNotVerified)
            <*> holder
    where
        c = assertedCredential assertion
        holder = case findActor a reg of
            Nothing -> failure [UnknownActor a]
            Just actor
                | actorRegisteredAt actor > e -> failure [UnknownActor a]
                | not (isActorActiveAt e actor) -> failure [RetiredActor a]
                | otherwise -> case findCredentialOwner c reg of
                    Just (owner, cred)
                        | actorId owner == a && credentialAddedAt cred <= e -> usable actor cred
                    _ -> failure [UnknownCredential c]
        usable actor cred
            | not (isCredentialActiveAt e cred) = failure [RevokedCredential c]
            | credentialKey cred /= assertedKey assertion = failure [ApprovalInvalid KeyMismatch]
            | otherwise = ok (actor, cred)


{- | 承認。検証を通ったものは 'verifyApproval' でだけ作れる（構成子もフィールドも公開しない。
レコード更新で役割を偽れないように）。

'draftApproval' は、承認の対象（Tx の内容）を決めるための下書き専用である。
下書きの承認では Tx を確定できない（'authorizeOperation' と確定の入口が拒否し、
受信側も証拠のない承認を受け付けない）。
-}
data ApprovedBy = ApprovedBy ActorId CredentialId ActorRole Epoch Bool
    deriving stock (Data, Eq, Generic, Show)


{- | 下書き用の承認。その Epoch で有効な利用者とパスキーがあるときだけ作れる。
確定には使えない（'approvedIsVerified' が偽）。
-}
draftApproval :: ActorRegistry -> Epoch -> ActorId -> Maybe ApprovedBy
draftApproval reg e a = do
    actor <- findActor a reg
    role <- roleAt e actor
    credential <- case activeCredentialsAt e actor of
        c : _ -> Just c
        [] -> Nothing
    if isActorActiveAt e actor
        then Just (ApprovedBy a (credentialId credential) role e False)
        else Nothing


approvedIsVerified :: ApprovedBy -> Bool
approvedIsVerified (ApprovedBy _ _ _ _ verified) = verified


approvedActor :: ApprovedBy -> ActorId
approvedActor (ApprovedBy a _ _ _ _) = a


approvedCredential :: ApprovedBy -> CredentialId
approvedCredential (ApprovedBy _ c _ _ _) = c


approvedRole :: ApprovedBy -> ActorRole
approvedRole (ApprovedBy _ _ r _ _) = r


approvedEpoch :: ApprovedBy -> Epoch
approvedEpoch (ApprovedBy _ _ _ e _) = e


-- | Tx の承認を検証する（AU3・AU4）。ApprovalDigest は Tx の正規化した内容から基盤が作る。
verifyApproval
    :: ActorRegistry
    -> Epoch
    -> Digest 'ApprovalPurpose
    -> ActorId
    -> PasskeyAssertion 'ApprovalPurpose
    -> Either [ActorError] ApprovedBy
verifyApproval reg e digest a assertion = do
    (actor, cred) <- verifyAssertion reg e digest a assertion
    case roleAt e actor of
        Just role -> Right (ApprovedBy a (credentialId cred) role e True)
        Nothing -> Left [UnknownActor a]


-- | サインインのチャレンジ（6.25.3）。前置きと各欄を境界付きで連結してハッシュする。
sessionDigest :: OrganizationId -> SessionTerms -> Digest 'SessionPurpose
sessionDigest org t =
    sha256Text . frameFields $
        [ "owl/actor-session/1"
        , idText org
        , idText (termsBook t)
        , idText (termsPeer t)
        , idText (termsSession t)
        , idText (termsActor t)
        , T.pack (iso8601Show (termsStartedAt t))
        , T.pack (iso8601Show (termsExpiresAt t))
        , epochText (termsEpoch t)
        ]
    where
        idText (Id u) = UUID.toText u
        epochText (Epoch n) = T.show n


-- | セッションの最大の長さ（12 時間）。
maxSessionLength :: NominalDiffTime
maxSessionLength = 12 * 60 * 60


-- 記録の主体 ------------------------------------------------------------------

-- | Tx の主体（6.25.2）。下から 'Declared' < 'Registered' < 'SignedIn' < 'Approved'。
data ActorClaim
    = -- | 名乗り。登録外の名前
      Declared Text
    | -- | 登録した利用者を名乗った。本人確認はない
      Registered ActorId
    | -- | サインイン中の利用者。本人確認はセッションの開始時
      SignedIn ActorId SessionId
    | -- | 本人確認のうえ、この Tx の内容を承認した
      Approved ActorId PasskeyEvidence
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 主体の段（AU6）。順序は確かさの順で、表示で下の段を上の段として扱わない。
data ClaimStrength = DeclaredClaim | RegisteredClaim | SignedInClaim | ApprovedClaim
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


claimStrength :: ActorClaim -> ClaimStrength
claimStrength = \case
    Declared _ -> DeclaredClaim
    Registered _ -> RegisteredClaim
    SignedIn _ _ -> SignedInClaim
    Approved _ _ -> ApprovedClaim


-- | 主体を検証する Tx の条件。
data ClaimContext = ClaimContext {
    claimEpoch :: Epoch
    , claimPeer :: PeerId
    , claimRecordedAt :: UTCTime
    }
    deriving stock (Data, Eq, Generic, Show)


{- | Tx の主体を検証する（AU4・AU10）。'Approved' は、同じ利用者・同じ Epoch の 'ApprovedBy' がなければ受け付けない。
'SignedIn' は、祖先（受け取った登録簿）にあり、同じ端末で、終わっておらず、期限内のセッションでだけ受け付ける。
-}
verifyClaim
    :: ActorRegistry -> ClaimContext -> ActorClaim -> Maybe ApprovedBy -> Either [ActorError] ()
verifyClaim reg ctx claim approval = case claim of
    Declared _ -> Right ()
    Registered a -> activeActor a
    SignedIn a s -> do
        activeActor a
        session <- maybe (Left [SessionInvalid SessionUnknown]) (Right . sessionStart) (findSession s reg)
        let
            terms = sessionTerms session
        toEither $
            (\() () () () -> ())
                <$> check (termsActor terms == a) (SessionInvalid SessionOtherActor)
                <*> check (termsPeer terms == claimPeer ctx) (SessionInvalid SessionOtherPeer)
                <*> check (maybe False (not . isSessionEnded) (findSession s reg)) (SessionInvalid SessionEnded)
                <*> check
                    (termsStartedAt terms <= claimRecordedAt ctx && claimRecordedAt ctx < termsExpiresAt terms)
                    (SessionInvalid SessionOutsidePeriod)
    Approved a _ -> case approval of
        Nothing -> Left [ApprovalMissing]
        Just by ->
            toEither $
                (\() () -> ())
                    <$> check (approvedActor by == a) (ApprovalInvalid OtherActor)
                    <*> check (approvedEpoch by == claimEpoch ctx) (ApprovalInvalid OtherEpoch)
    where
        e = claimEpoch ctx
        activeActor a = case findActor a reg of
            Just actor
                | actorRegisteredAt actor > e -> Left [UnknownActor a]
                | not (isActorActiveAt e actor) -> Left [RetiredActor a]
                | otherwise -> Right ()
            Nothing -> Left [UnknownActor a]


-- 本人確認を求める操作（6.25.5）---------------------------------------------

-- | 'ApprovalRequired' のとき承認を求める、他の集約の操作。利用者の登録簿の操作は 'Domain.Actor.decide' が判定する。
data Operation
    = -- | InvitePeer・AddPeer・ChangePeerRole・RevokePeer
      PeerAdministration
    | -- | RotateDataKey
      DataKeyRotation
    | -- | ClosePeriod・ReopenPeriod
      PeriodClosing
    | -- | 会計方針の変更
      AccountingPolicyChange
    | -- | Redact
      Redaction
    | -- | ResolveBranches
      BranchResolution
    | -- | 利用者の登録簿の管理（RegisterActor・ChangeActorRole・RetireActor・RevokeCredential・ChangeApprovalPolicy・InviteActor）
      ActorAdministration
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


requiredRoles :: Operation -> [ActorRole]
requiredRoles = \case
    PeerAdministration -> [Owner]
    DataKeyRotation -> [Owner]
    PeriodClosing -> [Owner, Member]
    AccountingPolicyChange -> [Owner, Member]
    Redaction -> [Owner]
    BranchResolution -> [Owner, Member]
    ActorAdministration -> [Owner]


{- | 操作の権限を、Tx の Epoch の方針で判定する（AU5・AU11）。
権限は検証済みの承認（'ApprovedBy'）でだけ示せる。サインイン（'SignedIn'）は承認の代わりにならない。
-}
authorizeOperation
    :: ActorRegistry -> Epoch -> Operation -> Maybe ApprovedBy -> Either [ActorError] ()
authorizeOperation reg e op approval = case policyAt e reg of
    ApprovalOptional -> Right ()
    ApprovalRequired -> case approval of
        Nothing -> Left [ApprovalMissing]
        Just by
            | not (approvedIsVerified by) -> Left [ApprovalMissing]
            | approvedEpoch by /= e -> Left [ApprovalInvalid OtherEpoch]
            | approvedRole by `notElem` requiredRoles op -> Left [ApproverNotPermitted (approvedActor by)]
            | otherwise -> Right ()
