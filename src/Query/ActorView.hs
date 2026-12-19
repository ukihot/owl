{- | 読み取りモデル：利用者と本人確認（設計書 6.25）。

登録簿の現在の Epoch での姿を示す。主体の段（名乗り・登録・サインイン・承認）は
混ぜずに返し、表示で下の段を上の段として扱わない（AU6）。
-}
module Query.ActorView
    ( ActorView (..)
    , CredentialView (..)
    , InvitationView (..)
    , actorViews
    , invitationViews
    , currentPolicy
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Domain.Actor
    ( ActorId
    , ActorRole
    , ApprovalPolicy
    , CredentialId
    , InvitationId
    , InvitationTarget
    , actorId
    , actorName
    , actorRegisteredAt
    , actorRetirement
    , credentialAddedAt
    , credentialId
    , credentialLabel
    , credentialRevocation
    , findAllActors
    , findAllInvitations
    , findCredentials
    , invitationExpiresAt
    , invitationTarget
    , isActorActiveAt
    , isCredentialActiveAt
    , isInvitationConsumed
    , policyAt
    , roleAt
    )
import Domain.Book.State (BookState, bookActors, bookMembership)
import Domain.Membership (membershipEpoch)
import Domain.Shared.Epoch (Epoch)


data CredentialView = CredentialView {
    credentialViewId :: CredentialId
    , credentialViewLabel :: Text
    , credentialViewAddedAt :: Epoch
    , credentialViewActive :: Bool
    }
    deriving stock (Eq, Show)


data ActorView = ActorView {
    actorViewId :: ActorId
    , actorViewName :: Text
    , actorViewRole :: Maybe ActorRole
    , actorViewActive :: Bool
    , actorViewRegisteredAt :: Epoch
    , actorViewCredentials :: [CredentialView]
    }
    deriving stock (Eq, Show)


data InvitationView = InvitationView {
    invitationViewId :: InvitationId
    , invitationViewTarget :: InvitationTarget
    , invitationViewExpiresAt :: UTCTime
    , invitationViewConsumed :: Bool
    }
    deriving stock (Eq, Show)


-- | 現在の Epoch での利用者の一覧（登録順ではなく ID 順）。
actorViews :: BookState -> [ActorView]
actorViews state = case bookActors state of
    Nothing -> []
    Just registry ->
        [ ActorView {
            actorViewId = actorId actor
            , actorViewName = actorName actor
            , actorViewRole = roleAt epoch actor
            , actorViewActive =
                isActorActiveAt epoch actor && actorRetirement actor == Nothing
            , actorViewRegisteredAt = actorRegisteredAt actor
            , actorViewCredentials =
                [ CredentialView
                    (credentialId credential)
                    (credentialLabel credential)
                    (credentialAddedAt credential)
                    ( isCredentialActiveAt epoch credential
                        && credentialRevocation credential == Nothing
                    )
                | credential <- findCredentials actor
                ]
            }
        | actor <- findAllActors registry
        ]
    where
        epoch = membershipEpoch (bookMembership state)


-- | 招待の一覧。秘密のハッシュは示さない。
invitationViews :: BookState -> [InvitationView]
invitationViews state = case bookActors state of
    Nothing -> []
    Just registry ->
        [ InvitationView
            invitation
            (invitationTarget found)
            (invitationExpiresAt found)
            (isInvitationConsumed found)
        | (invitation, found) <- findAllInvitations registry
        ]


-- | 現在の Epoch で効いている承認の方針。組織がなければ 'Nothing'。
currentPolicy :: BookState -> Maybe ApprovalPolicy
currentPolicy state =
    policyAt (membershipEpoch (bookMembership state)) <$> bookActors state
