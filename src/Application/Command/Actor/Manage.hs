{- | 利用者と本人確認のユースケース（設計書 6.25、FR-ACT-*）。

判断はすべて 'Domain.Actor.decide' が行う。ここでは実行文脈から
'Domain.Actor.ActorContext' を組み立て、一つの Tx にまとめるだけである。
承認・所有の証明の検証済みの事実は文脈（'envApproval'・'envProofAssertions'）で受け取る。
-}
module Application.Command.Actor.Manage
    ( registerActor
    , inviteActor
    , joinActor
    , addCredential
    , revokeCredential
    , changeActorRole
    , retireActor
    , changeApprovalPolicy
    , signInActor
    , signOutActor
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Domain.Actor
    ( ActorCommand (..)
    , ActorContext (..)
    , ActorId
    , ActorRole
    , ApprovalPolicy
    , CredentialId
    , InvitationId
    , InvitationSecret
    , InvitationTarget
    , NewCredential
    , PasskeyAssertion
    , SessionId
    , SessionTerms
    )
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookIdentity
    , bookMembership
    )
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipEpoch)
import Domain.Shared.Digest (Digest, HashPurpose (..))
import Domain.Shared.Reason (Reason)


actorContext :: CommandEnv -> BookState -> ActorContext
actorContext env state =
    ActorContext {
        ctxBook = maybe (freshId 9 env) bookId (bookIdentity state)
        , ctxPeer = envPeer env
        , ctxEpoch = membershipEpoch (bookMembership state)
        , ctxRecordedAt = envRecordedAt env
        , ctxApproval = envApproval env
        , ctxRootSigned = False
        , ctxProofDigest = envProofDigest env
        , ctxProofs = envProofAssertions env
        , ctxDraft = envDraft env
        }


runActor
    :: CommandEnv -> BookState -> ActorCommand -> Either AppError (Committed ())
runActor env state command =
    commitCommands env state (WriteActor (actorContext env state) command :| [])


registerActor
    :: CommandEnv -> BookState -> Text -> ActorRole -> Either AppError (Committed ActorId)
registerActor env state name role =
    let
        actor = freshId 1 env
    in
        (actor <$) <$> runActor env state (RegisterActor actor name role)


inviteActor
    :: CommandEnv
    -> BookState
    -> InvitationTarget
    -> UTCTime
    -> Digest 'InvitationPurpose
    -> Either AppError (Committed InvitationId)
inviteActor env state target expires secretHash =
    let
        invitation = freshId 1 env
    in
        (invitation <$) <$> runActor env state (InviteActor invitation target secretHash expires)


joinActor
    :: CommandEnv
    -> BookState
    -> InvitationId
    -> InvitationSecret
    -> ActorId
    -> NewCredential
    -> Either AppError (Committed ())
joinActor env state invitation secret actor credential =
    runActor env state (JoinActor invitation secret actor credential)


addCredential
    :: CommandEnv -> BookState -> ActorId -> NewCredential -> Either AppError (Committed ())
addCredential env state actor credential =
    runActor env state (AddCredential actor credential)


revokeCredential
    :: CommandEnv
    -> BookState
    -> ActorId
    -> CredentialId
    -> Reason
    -> Either AppError (Committed ())
revokeCredential env state actor credential reason =
    runActor env state (RevokeCredential actor credential reason)


changeActorRole
    :: CommandEnv -> BookState -> ActorId -> ActorRole -> Either AppError (Committed ())
changeActorRole env state actor role =
    runActor env state (ChangeActorRole actor role)


retireActor
    :: CommandEnv -> BookState -> ActorId -> Reason -> Either AppError (Committed ())
retireActor env state actor reason =
    runActor env state (RetireActor actor reason)


changeApprovalPolicy
    :: CommandEnv -> BookState -> ApprovalPolicy -> Either AppError (Committed ())
changeApprovalPolicy env state policy =
    runActor env state (ChangeApprovalPolicy policy)


signInActor
    :: CommandEnv
    -> BookState
    -> SessionTerms
    -> PasskeyAssertion 'SessionPurpose
    -> Either AppError (Committed ())
signInActor env state terms assertion =
    runActor env state (SignIn terms assertion)


signOutActor
    :: CommandEnv -> BookState -> SessionId -> Either AppError (Committed ())
signOutActor env state session =
    runActor env state (SignOut session)
