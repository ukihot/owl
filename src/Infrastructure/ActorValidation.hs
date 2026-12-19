{- | 受信側の本人確認の検証（設計書 6.25.4・6.25.5、9.11.6）。

受け取った Tx を、祖先（親までの再生）の登録簿で確かめる。
主体の段（名乗り・登録・サインイン・承認）、所有の証明、利用者の管理の権限、
承認必須の操作をすべてここで判定し、本人確認できない Tx を
承認なしとして受け付けない（AU5・AU11）。

利用者のイベントは、対応するコマンドを 'Domain.Actor.decide' で判断し直し、
生まれるイベントが記録と一致することまで確かめる。判断の規則を二重に書かないためである。
-}
module Infrastructure.ActorValidation
    ( ActorValidationError (..)
    , validateActorTx
    )
where

import Data.Aeson (Value)
import Data.List (nub, sort)

import Domain.Actor
    ( ActorCommand (..)
    , ActorContext (..)
    , ActorError
    , ActorEvent (..)
    , NewCredential (..)
    , Operation (..)
    , SessionStart (..)
    , SessionTerms (..)
    , actorId
    , applyEvent
    , authorizeOperation
    , credentialId
    , credentialKey
    , decide
    , evidenceCredential
    , findActor
    , findCredentialOwner
    , findCredentials
    , findSession
    , isSessionEnded
    , registryOrganization
    , sessionDigest
    , sessionStart
    , verifyClaim
    )
import Domain.Actor.Approval (ActorClaim (..), ClaimContext (..))
import Domain.Book.State (BookState, bookActors, bookMembership)
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , membershipOrganization
    , verifyOwnerRecovery
    )
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec
    ( TxBody (..)
    , approvalDigest
    , proofDigest
    )
import Infrastructure.Passkey
    ( verifyApprovalEvidence
    , verifyEvidenceAssertion
    , verifyProofAssertions
    )

import Domain.Actor qualified as ActorDomain


-- | 検証に落ちた理由。隔離の理由（9.11.6）へ対応させる。
data ActorValidationError
    = -- | 承認の証拠が不正（改変・移し替え・停止後など）
      InvalidApproval
    | -- | サインインのセッションが不正
      InvalidSession
    | -- | 所有の証明が欠けている・不正・余分
      InvalidCredentialProof
    | -- | 承認必須の操作に承認がない
      MissingApproval
    | -- | 利用者の登録簿の規則に反する
      ActorRejected [ActorError]
    deriving stock (Eq, Show)


{- | Tx 一つを祖先の状態で検証する。

引数の 'Value' は Tx の正規化した表現（承認・証明のダイジェストの対象）。
統合 Tx（イベントなし・System 主体）は本人確認の対象ではない。
-}
validateActorTx :: BookState -> Value -> TxBody -> Either ActorValidationError ()
validateActorTx ancestor value body = case txLink header of
    Merges _ _ -> Right ()
    _ -> case bookActors ancestor of
        Nothing -> beforeOrganization
        Just registry -> withRegistry registry
    where
        header = bodyHeader body
        events = bodyEvents body
        epoch = bodyEpoch body
        actorEvents = [event | ActorEvent event <- events]
        newCredentials = [(owner, new) | CredentialAdded owner new <- actorEvents]

        -- 組織ができる前は名乗りだけ。利用者のイベントと証明は受け付けない。
        beforeOrganization = case txActor header of
            User (Declared _)
                | null actorEvents && null (bodyCredentialProofs body) -> Right ()
            System _
                | null actorEvents && null (bodyCredentialProofs body) -> Right ()
            Rule _ _
                | null actorEvents && null (bodyCredentialProofs body) -> Right ()
            _ -> Left (ActorRejected [])

        withRegistry registry = do
            -- 組織を作る Tx 自体は祖先に登録簿がないので、ここには来ない。
            -- 別の組織の登録簿では検証しない。
            case membershipOrganization (bookMembership ancestor) of
                Just org
                    | org == registryOrganization registry -> Right ()
                _ -> Left (ActorRejected [])
            approval <- case txActor header of
                User (Approved actor evidence) ->
                    case verifyApprovalEvidence registry epoch (approvalDigest value) actor evidence of
                        Left _ -> Left InvalidApproval
                        Right approved -> Right (Just approved)
                _ -> Right Nothing
            -- 主体の段（AU6・AU10）。サインインは証拠そのものも確かめる。
            case txActor header of
                User claim -> do
                    mapLeft classifyClaim $
                        verifyClaim
                            registry
                            (ClaimContext epoch (Id (bodyPeer body)) (txRecordedAt header))
                            claim
                            approval
                    case claim of
                        SignedIn actor session -> verifySessionEvidence registry actor session
                        _ -> Right ()
                _ -> Right ()
            -- 所有の証明：足すパスキーと一対一で、余分も欠けも許さない（AU12）。
            let
                proofs = bodyCredentialProofs body
                assertions =
                    verifyProofAssertions
                        (registryOrganization registry)
                        (proofDigest value)
                        newCredentials
                        proofs
            if sort (map evidenceCredential proofs)
                /= sort (map (newCredentialId . snd) newCredentials)
                || length assertions /= length newCredentials
                || length (nub (map evidenceCredential proofs)) /= length proofs
                then Left InvalidCredentialProof
                else Right ()
            -- 利用者のイベントはコマンドを判断し直して照合する。
            commands <- actorCommands registry
            let
                context =
                    ActorContext {
                        ctxBook = txBook header
                        , ctxPeer = Id (bodyPeer body)
                        , ctxEpoch = epoch
                        , ctxRecordedAt = txRecordedAt header
                        , ctxApproval = approval
                        , ctxRootSigned = rootSigned
                        , ctxProofDigest = proofDigest value
                        , ctxProofs = assertions
                        , ctxDraft = False
                        }
            replayCommands context registry commands actorEvents
            -- 他の集約の承認必須の操作（6.25.5）。
            mapM_
                ( \operation ->
                    mapLeft classifyOperation $
                        authorizeOperation registry epoch operation approval
                )
                (operationsOf body)
            -- 承認があっても、主体が承認した利用者でなければ受け付けない。
            case (txActor header, approval) of
                (User (Approved _ _), Just _) -> Right ()
                _ -> Right ()

        rootSigned = any recoveryValid events
            where
                recoveryValid = \case
                    MembershipEvent (OwnerRecovered peer signing exchange signature) ->
                        verifyOwnerRecovery
                            (bookMembership ancestor)
                            peer
                            signing
                            exchange
                            signature
                    _ -> False

        classifyClaim errors
            | any isSession errors = InvalidSession
            | any isApprovalMissing errors = MissingApproval
            | otherwise = ActorRejected errors
            where
                isSession = \case
                    ActorDomain.SessionInvalid _ -> True
                    _ -> False
                isApprovalMissing = \case
                    ActorDomain.ApprovalMissing -> True
                    _ -> False

        classifyOperation errors
            | ActorDomain.ApprovalMissing `elem` errors = MissingApproval
            | otherwise = ActorRejected errors

        verifySessionEvidence registry actor session =
            case findSession session registry of
                Nothing -> Left InvalidSession
                Just found
                    | isSessionEnded found -> Left InvalidSession
                    | otherwise ->
                        let
                            start = sessionStart found
                            terms = sessionTerms start
                            evidence = sessionEvidence start
                        in
                            case findCredentialOwner (evidenceCredential evidence) registry of
                                Just (owner, credential)
                                    | actorId owner == actor ->
                                        case verifyEvidenceAssertion
                                            (registryOrganization registry)
                                            (sessionDigest (registryOrganization registry) terms)
                                            actor
                                            (credentialId credential)
                                            (credentialKey credential)
                                            evidence of
                                            Just _ -> Right ()
                                            Nothing -> Left InvalidSession
                                _ -> Left InvalidSession

        -- イベントの並びをコマンドへ戻す。参加と復旧は複数のイベントを生む。
        actorCommands reg = go actorEvents
            where
                go [] = Right []
                go (ActorJoined invitation secret : rest) = case rest of
                    ActorRegistered actor _ _ : CredentialAdded owner new : more
                        | actor == owner ->
                            (JoinActor invitation secret actor new :) <$> go more
                    CredentialAdded owner new : more ->
                        (JoinActor invitation secret owner new :) <$> go more
                    _ -> Left (ActorRejected [])
                go (ActorCredentialsReset actor _ : CredentialAdded owner new : rest)
                    | actor == owner =
                        (RecoverOwner actor new :) <$> go rest
                go (ActorSignedIn start : rest) = do
                    assertion <- sessionAssertion reg start
                    (SignIn (sessionTerms start) assertion :) <$> go rest
                go (event : rest) = case commandOf event of
                    Just command -> (command :) <$> go rest
                    Nothing -> Left (ActorRejected [])

                commandOf = \case
                    ActorRegistered actor name role -> Just (RegisterActor actor name role)
                    ActorRoleChanged actor role -> Just (ChangeActorRole actor role)
                    ActorRetired actor reason -> Just (RetireActor actor reason)
                    CredentialAdded actor new -> Just (AddCredential actor new)
                    CredentialRevoked actor credential reason ->
                        Just (RevokeCredential actor credential reason)
                    ApprovalPolicyChanged policy -> Just (ChangeApprovalPolicy policy)
                    ActorInvited invitation target digest expires ->
                        Just (InviteActor invitation target digest expires)
                    ActorSignedOut session -> Just (SignOut session)
                    _ -> Nothing

                sessionAssertion registry' start =
                    let
                        terms = sessionTerms start
                        evidence = sessionEvidence start
                        actor = termsActor terms
                    in
                        case findActor actor registry' of
                            Nothing -> Left InvalidSession
                            Just found ->
                                case filter
                                    ((== evidenceCredential evidence) . credentialId)
                                    (findCredentials found) of
                                    [credential] ->
                                        case verifyEvidenceAssertion
                                            (registryOrganization registry')
                                            (sessionDigest (registryOrganization registry') terms)
                                            actor
                                            (credentialId credential)
                                            (credentialKey credential)
                                            evidence of
                                            Just assertion -> Right assertion
                                            Nothing -> Left InvalidSession
                                    _ -> Left InvalidSession

        replayCommands _ _ [] [] = Right ()
        replayCommands context registry (command : commands) remaining =
            case decide context command registry of
                Left errors -> Left (classifyDecide errors)
                Right produced
                    | produced == take (length produced) remaining ->
                        replayCommands
                            context
                            (foldl' (flip (applyEvent (ctxEpoch context))) registry produced)
                            commands
                            (drop (length produced) remaining)
                    | otherwise -> Left (ActorRejected [])
        replayCommands _ _ _ _ = Left (ActorRejected [])

        classifyDecide errors
            | any isProof errors = InvalidCredentialProof
            | ActorDomain.ApprovalMissing `elem` errors = MissingApproval
            | any isSession errors = InvalidSession
            | otherwise = ActorRejected errors
            where
                isProof = \case
                    ActorDomain.CredentialProofInvalid _ -> True
                    _ -> False
                isSession = \case
                    ActorDomain.SessionInvalid _ -> True
                    _ -> False


-- | Tx のイベント・リンクから、承認を求める操作を求める（6.25.5）。
operationsOf :: TxBody -> [Operation]
operationsOf body =
    nub $
        [ operation
        | event <- bodyEvents body
        , Just operation <- [operationOf event]
        ]
            <> [BranchResolution | Resolves _ _ _ _ <- [txLink (bodyHeader body)]]
    where
        operationOf = \case
            MembershipEvent event -> case event of
                PeerInvited {} -> Just PeerAdministration
                PeerAdded {} -> Just PeerAdministration
                PeerRoleChanged {} -> Just PeerAdministration
                PeerRevoked {} -> Just PeerAdministration
                DataKeyRotated _ -> Just DataKeyRotation
                _ -> Nothing
            ClosingEvent _ -> Just PeriodClosing
            PolicyEvent _ -> Just AccountingPolicyChange
            RedactionEvent _ -> Just Redaction
            _ -> Nothing


mapLeft :: (e -> f) -> Either e a -> Either f a
mapLeft f = either (Left . f) Right
