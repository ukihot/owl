{- | 本人確認を伴うユースケースの実行（設計書 6.25.5・6.25.8）。

承認の対象は Tx の内容そのものなので、まず下書きで判断してイベントを決め、
その Tx に対する承認（と、パスキーを足す場合は所有の証明）をスマートフォンで得てから、
検証済みの承認で判断し直して確定する。下書きと確定でイベントが違えば確定しない。
本人確認ができなければ、承認なしの確定へ切り替えない（AU5）。
-}
module Infrastructure.OpenBook.Actor
    ( ActorFailure (..)
    , ProofCeremony
    , runApprovedUseCase
    , runProofUseCase
    , approvalCandidates
    , LocalSession (..)
    , loadLocalSession
    , saveLocalSession
    , clearLocalSession
    , currentClaim
    , ActorInviteCode (..)
    , encodeActorInviteCode
    , decodeActorInviteCode
    , newInvitationSecret
    , defaultApprover
    , bookPolicy
    , newActorId
    , newSessionId
    )
where

import Control.Exception (IOException, try)
import Control.Monad (guard, when)
import Crypto.Random (getRandomBytes)
import Data.Aeson (object, (.:), (.=))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Hasskey (Options)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as AesonTypes
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Application.Command.Env (CommandEnv (..), Committed (..))
import Application.Command.Error (AppError)
import Domain.Actor
    ( ActorCredential
    , ActorEvent (..)
    , ActorId
    , ActorRole (..)
    , ApprovalPolicy
    , BookId
    , InvitationId
    , InvitationSecret
    , NewCredential
    , OrganizationId
    , PasskeyEvidence
    , SessionId
    , SessionStart (..)
    , SessionTerms (..)
    , activeCredentialsAt
    , actorId
    , assertedEvidence
    , draftApproval
    , findActor
    , findAllActors
    , findSession
    , invitationSecretBytes
    , isActorActiveAt
    , isSessionEnded
    , mkInvitationSecret
    , policyAt
    , roleAt
    , sessionStart
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book
    ( BookState
    , TxHeader (..)
    , bookActors
    , bookMembership
    )
import Domain.Event (DomainEvent (..))
import Domain.Membership (membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (Digest, HashPurpose (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec
    ( Stored (..)
    , approvalDigest
    , encodeTxBodyWithProofs
    , parseStored
    , proofDigest
    )
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Session
    ( Failure (..)
    , OpenBook (..)
    , commandEnvFor
    , saveCommitted
    )
import Infrastructure.Passkey
    ( PasskeyFailure
    , authenticatePasskey
    , verifyApprovalEvidence
    , verifyProofAssertions
    )
import Infrastructure.Store.Layout (stateDir, writeDurably)


-- | 本人確認を伴う実行の失敗。帳簿は変わらない。
data ActorFailure
    = -- | ユースケース・保存の失敗
      ActorRefused Failure
    | -- | 本人確認ができなかった（E-ACT-002）
      ActorPasskeyFailed PasskeyFailure
    | -- | 承認できる利用者・パスキーがない
      ActorNoApprover
    | -- | 下書きと確定でイベントが変わった
      ActorDraftChanged
    deriving stock Show


{- | 足すパスキーの所有の証明を得る手順。

ProofDigest と、足すパスキー（所有者と内容）を受け取り、証明の証拠を返す。
登録したばかりのパスキーで認証する実装は呼び出し側が渡す。
-}
type ProofCeremony =
    Digest 'CredentialProofPurpose
    -> [(ActorId, NewCredential)]
    -> IO (Either PasskeyFailure [PasskeyEvidence])


-- | その Epoch で承認できる利用者とパスキー。
approvalCandidates :: BookState -> [(ActorId, ActorCredential)]
approvalCandidates state = case bookActors state of
    Nothing -> []
    Just registry ->
        [ (actorId actor, credential)
        | actor <- findAllActors registry
        , credential <- activeCredentialsAt epoch actor
        ]
    where
        epoch = membershipEpoch (bookMembership state)


-- | 承認を伴って実行する。主体は承認した利用者の 'Approved' になる。
runApprovedUseCase
    :: OpenBook
    -> Options
    -> ActorId
    -- ^ 承認する利用者（承認の対象に Actor ID が含まれるため、先に決める）
    -> ProofCeremony
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either ActorFailure (OpenBook, r))
runApprovedUseCase session options approver =
    runActorUseCase (Just (options, approver)) session


{- | 所有の証明だけを伴って実行する（最初のパスキー・招待による参加）。

主体は呼び出し側が開いた帳簿の主体のままにする。権限は招待・端末の署名が示す。
-}
runProofUseCase
    :: OpenBook
    -> ProofCeremony
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either ActorFailure (OpenBook, r))
runProofUseCase session proofCeremony useCase =
    runActorUseCase Nothing session proofCeremony useCase


runActorUseCase
    :: Maybe (Options, ActorId)
    -> OpenBook
    -> ProofCeremony
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either ActorFailure (OpenBook, r))
runActorUseCase approvalOptions session proofCeremony useCase
    | openedDiverged session = pure (Left (ActorRefused Diverged))
    | otherwise = case (bookActors state, membershipOrganization (bookMembership state)) of
        (Just registry, Just org) -> do
            baseEnv <- commandEnvFor session
            let
                epoch = membershipEpoch (bookMembership state)
                candidates = case approvalOptions of
                    Just (_, approver) ->
                        filter ((== approver) . fst) (approvalCandidates state)
                    Nothing -> approvalCandidates state
                draftActor = case approvalOptions of
                    Just (_, approver) -> approver
                    Nothing -> case candidates of
                        (actor, _) : _ -> actor
                        [] -> Id (openedPeer session)
                draftEnv =
                    baseEnv {
                        envActor =
                            case approvalOptions of
                                Just _ -> User (Registered draftActor)
                                Nothing -> openedActor session
                        , envApproval = draftApproval registry epoch draftActor
                        , envDraft = True
                        }
            case useCase draftEnv state of
                Left err -> pure (Left (ActorRefused (Refused err)))
                Right draft -> do
                    let
                        events = toList (committedEvents draft)
                        newCredentials =
                            [ (owner, new)
                            | ActorEvent (CredentialAdded owner new) <- events
                            ]
                        digestOf tx = fst <$> Map.lookup tx (openedHistory session)
                        bodyWith proofs actor =
                            encodeTxBodyWithProofs
                                digestOf
                                (openedPeer session)
                                epoch
                                (committedTx draft) {txActor = actor}
                                events
                                proofs
                    case bodyWith [] (envActor draftEnv) of
                        Left _ -> pure (Left ActorDraftChanged)
                        Right body -> do
                            proofsResult <-
                                if null newCredentials
                                    then pure (Right [])
                                    else proofCeremony (proofDigest body) newCredentials
                            case proofsResult of
                                Left failure -> pure (Left (ActorPasskeyFailed failure))
                                Right proofs -> case approvalOptions of
                                    Nothing ->
                                        finish
                                            baseEnv {
                                                envCredentialProofs = proofs
                                                , envProofAssertions =
                                                    verifyProofAssertions
                                                        org
                                                        (proofDigest body)
                                                        newCredentials
                                                        proofs
                                                , envProofDigest = proofDigest body
                                                }
                                            events
                                    Just (options, _) ->
                                        case bodyWith proofs (User (Registered draftActor)) of
                                            Left _ -> pure (Left ActorDraftChanged)
                                            Right bodyWithProofs -> do
                                                authenticated <-
                                                    authenticatePasskey
                                                        options
                                                        org
                                                        (approvalDigest bodyWithProofs)
                                                        candidates
                                                case authenticated of
                                                    Left failure ->
                                                        pure (Left (ActorPasskeyFailed failure))
                                                    Right (approver, assertion) -> do
                                                        let
                                                            evidence = assertedEvidence assertion
                                                        case verifyApprovalEvidence
                                                            registry
                                                            epoch
                                                            (approvalDigest bodyWithProofs)
                                                            approver
                                                            evidence of
                                                            Left _ -> pure (Left ActorNoApprover)
                                                            Right approvedBy ->
                                                                finish
                                                                    baseEnv {
                                                                        envActor =
                                                                            User (Approved approver evidence)
                                                                        , envApproval = Just approvedBy
                                                                        , envCredentialProofs = proofs
                                                                        , envProofAssertions =
                                                                            verifyProofAssertions
                                                                                org
                                                                                (proofDigest body)
                                                                                newCredentials
                                                                                proofs
                                                                        , envProofDigest = proofDigest body
                                                                        }
                                                                    events
        _ -> pure (Left ActorNoApprover)
    where
        state = openedState session
        finish env events = case useCase env state of
            Left err -> pure (Left (ActorRefused (Refused err)))
            Right committed
                | toList (committedEvents committed) /= events ->
                    pure (Left ActorDraftChanged)
                | otherwise ->
                    either (Left . ActorRefused) Right <$> saveCommitted session committed


-- セッション（6.25.3） -------------------------------------------------------

{- | この端末のサインインの記録。帳簿のローカル状態に置き、同期しない。

秘密は含まない。セッションの有効性は登録簿（祖先の 'ActorSignedIn'）で確かめるので、
このファイルだけではサインインを主張できない。
-}
data LocalSession = LocalSession {
    localSessionActor :: ActorId
    , localSessionId :: SessionId
    , localSessionExpiresAt :: UTCTime
    }
    deriving stock (Eq, Show)


sessionFile :: FilePath -> FilePath
sessionFile root = stateDir root </> "session.json"


loadLocalSession :: FilePath -> IO (Maybe LocalSession)
loadLocalSession root = do
    bytes <- try (BS.readFile (sessionFile root)) :: IO (Either IOException ByteString)
    pure $ case bytes of
        Left _ -> Nothing
        Right raw -> Aeson.decodeStrict raw >>= parseSession
    where
        parseSession = AesonTypes.parseMaybe $ Aeson.withObject "session" \o -> do
            actor <- o .: "actor" >>= stored
            session <- o .: "session" >>= stored
            expires <- o .: "expiresAt"
            pure (LocalSession actor session expires)
        stored value = either fail pure (parseStored value)


saveLocalSession :: FilePath -> LocalSession -> IO ()
saveLocalSession root session = do
    createDirectoryIfMissing True (stateDir root)
    writeDurably
        root
        False
        (sessionFile root)
        ( Aeson.encode
            ( object
                [ "actor" .= toStored (localSessionActor session)
                , "session" .= toStored (localSessionId session)
                , "expiresAt" .= localSessionExpiresAt session
                ]
            )
        )


clearLocalSession :: FilePath -> IO ()
clearLocalSession root = do
    exists <- doesFileExist (sessionFile root)
    when exists (removeFile (sessionFile root))


{- | 現在の主体の段。サインインが有効なら 'SignedIn'、既定の利用者が
登録簿にいれば 'Registered'、どちらでもなければ名乗り。
-}
currentClaim
    :: OpenBook
    -> Maybe ActorId
    -- ^ 既定の利用者（端末の設定）
    -> IO (Actor, Maybe LocalSession)
currentClaim session defaultActor = do
    now <- getCurrentTime
    local <- loadLocalSession (openedRoot session)
    let
        state = openedState session
        validLocal = case local of
            Just found
                | localSessionExpiresAt found > now
                , Just registry <- bookActors state
                , Just actor <- findActor (localSessionActor found) registry
                , isActorActiveAt epoch actor
                , Just stored <- findSession (localSessionId found) registry
                , not (isSessionEnded stored)
                , termsPeer (sessionTerms (sessionStart stored)) == Id (openedPeer session)
                , termsActor (sessionTerms (sessionStart stored)) == localSessionActor found
                , termsExpiresAt (sessionTerms (sessionStart stored)) > now ->
                    Just found
            _ -> Nothing
        epoch = membershipEpoch (bookMembership state)
    pure $ case validLocal of
        Just found ->
            ( User (SignedIn (localSessionActor found) (localSessionId found))
            , Just found
            )
        Nothing -> case defaultActor of
            Just actor
                | Just registry <- bookActors state
                , Just found <- findActor actor registry
                , isActorActiveAt epoch found ->
                    (User (Registered actor), Nothing)
            _ -> (openedActor session, Nothing)


-- 招待コード（6.25.6） -------------------------------------------------------

{- | 利用者の招待コード。組織・帳簿・招待・秘密・期限。

秘密を含むので表示は招待した側の一度だけ。'Show' では中身を示さない。
-}
data ActorInviteCode = ActorInviteCode {
    actorCodeOrganization :: OrganizationId
    , actorCodeBook :: BookId
    , actorCodeInvitation :: InvitationId
    , actorCodeSecret :: InvitationSecret
    , actorCodeExpiresAt :: UTCTime
    }
    deriving stock Eq


instance Show ActorInviteCode where
    show _ = "<利用者の招待コード>"


encodeActorInviteCode :: ActorInviteCode -> Text
encodeActorInviteCode code =
    T.intercalate
        "."
        [ "owl-actor-invite/1"
        , UUID.toText (unId (actorCodeOrganization code))
        , UUID.toText (unId (actorCodeBook code))
        , UUID.toText (unId (actorCodeInvitation code))
        , TE.decodeUtf8 (convertToBase Base16 (invitationSecretBytes (actorCodeSecret code)))
        , T.show (floor (utcTimeToPOSIXSeconds (actorCodeExpiresAt code)) :: Integer)
        ]
    where
        unId (Id u) = u


decodeActorInviteCode :: Text -> Maybe ActorInviteCode
decodeActorInviteCode text = case T.splitOn "." text of
    ["owl-actor-invite/1", org, book, invitation, secret, expiry] -> do
        org' <- Id <$> UUID.fromText org
        book' <- Id <$> UUID.fromText book
        invitation' <- Id <$> UUID.fromText invitation
        secret' <-
            either
                (const Nothing)
                (\raw -> mkInvitationSecret raw)
                (convertFromBase Base16 (TE.encodeUtf8 secret))
        expiry' <- readInteger expiry
        guard (expiry' > 0)
        pure
            ( ActorInviteCode
                org'
                book'
                invitation'
                secret'
                (posixSecondsToUTCTime (fromIntegral (expiry' :: Integer)))
            )
    _ -> Nothing
    where
        readInteger t = case reads (T.unpack t) of
            [(n, "")] -> Just n
            _ -> Nothing


-- | 招待の秘密を新しく作る（32 バイト）。記録するのはハッシュだけ。
newInvitationSecret :: IO InvitationSecret
newInvitationSecret = do
    bytes <- getRandomBytes 32
    case mkInvitationSecret bytes of
        Just secret -> pure secret
        Nothing -> newInvitationSecret


-- 承認する利用者の解決 --------------------------------------------------------

{- | 承認できる利用者。既定の利用者が有効なパスキーを持てばその人、
なければ有効なパスキーを持つ Owner の先頭。いなければ 'Nothing'。
-}
defaultApprover :: OpenBook -> Maybe ActorId -> Maybe ActorId
defaultApprover session preferred =
    case filter (canApprove . fst) (approvalCandidates state) of
        candidates
            | Just actor <- preferred
            , actor `elem` map fst candidates ->
                Just actor
            | otherwise -> case filter (isOwner . fst) candidates of
                (actor, _) : _ -> Just actor
                [] -> fst <$> listToMaybe candidates
    where
        state = openedState session
        epoch = membershipEpoch (bookMembership state)
        canApprove _ = True
        isOwner actor = case bookActors state >>= findActor actor of
            Just found -> roleAt epoch found == Just Owner
            Nothing -> False


-- | 現在の方針。組織がなければ 'Nothing'。
bookPolicy :: OpenBook -> Maybe ApprovalPolicy
bookPolicy session =
    policyAt
        (membershipEpoch (bookMembership (openedState session)))
        <$> bookActors (openedState session)


-- | 新しい利用者の識別子。
newActorId :: IO ActorId
newActorId = generateId


-- | 新しいセッションの識別子。
newSessionId :: IO SessionId
newSessionId = generateId
