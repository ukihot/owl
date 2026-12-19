{- | コントローラー：利用者と本人確認（@owl actor@・@signin@・@signout@・@whoami@）。

判断はドメインと基盤層にあり、ここは入力の受け取りと表示だけを行う。
承認が必要な操作はパスキーの儀式を通し、失敗したら何も変更しない（AU5）。
-}
module Interface.Controller.Actor.Manage
    ( runActors
    , runSignIn
    , runSignOut
    , runWhoAmI
    )
where

import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Actor.Manage
    ( addCredential
    , changeActorRole
    , changeApprovalPolicy
    , inviteActor
    , joinActor
    , registerActor
    , retireActor
    , revokeCredential
    , signInActor
    , signOutActor
    )
import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Domain.Actor
    ( ActorId
    , ActorRole (..)
    , ApprovalPolicy (..)
    , CredentialId
    , InvitationTarget (..)
    , SessionTerms (..)
    , findInvitation
    , hashInvitationSecret
    , invitationTarget
    , maxSessionLength
    , sessionDigest
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book (BookState, bookActors, bookIdentity, bookMembership)
import Domain.Book.Settings (bookId)
import Domain.Membership (membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Id (Id (..), displayId, parseId)
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Domain.Shared.Reason (mkReason)
import Infrastructure.OpenBook hiding (ApprovalRequired, Malformed)
import Interface.Catalog.Cli.Actor
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (ActorAction (..), SecretText (..))
import Interface.Preferences (loadDefaultActor, saveDefaultActor)
import Interface.Presenter.Actor.Manage
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Query.ActorView (ActorView (..), CredentialView (..), actorViews, currentPolicy)


-- | 鍵の置き場、この端末、帳簿のフォルダ。
runActors :: Language -> KeyStore -> UUID -> FilePath -> ActorAction -> IO Outcome
runActors lang keys peer book action = withSession \session ->
    case action of
        SetupActorAction name withPasskey label requireApproval ->
            setup lang session name withPasskey label requireApproval
        InviteActorAction name role ->
            invite lang session (NewActor name role)
        InvitePasskeyAction target -> case resolveActor lang session target of
            Left outcome -> pure outcome
            Right actor -> invite lang session (ExistingActor actor)
        JoinActorAction (SecretText code) label -> join lang session code label
        ListActorsAction -> pure (listOutcome lang session Nothing)
        ShowActorAction wanted -> pure $ case wanted of
            Nothing -> listOutcome lang session Nothing
            Just text -> case resolveActor lang session text of
                Left outcome -> outcome
                Right actor -> listOutcome lang session (Just actor)
        ChangeActorRoleAction text role -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor ->
                administer lang session (\env state -> changeActorRole env state actor role)
                    >>= pure
                        . either
                            id
                            (const (succeeded [roleChangedText lang (actorNameOf session actor) (roleText lang (Just role))]))
        RetireActorAction text reason -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor -> case mkReason reason of
                Left _ -> pure (failed (badReasonText lang) 2)
                Right reason' ->
                    administer lang session (\env state -> retireActor env state actor reason')
                        >>= pure . either id (const (succeeded [retiredText lang (actorNameOf session actor)]))
        RevokePasskeyAction text label reason -> case resolveActor lang session text of
            Left outcome -> pure outcome
            Right actor -> case mkReason reason of
                Left _ -> pure (failed (badReasonText lang) 2)
                Right reason' -> case credentialOf session actor label of
                    Nothing -> pure (failed (credentialNotFoundText lang label) 1)
                    Just credential ->
                        administer
                            lang
                            session
                            (\env state -> revokeCredential env state actor credential reason')
                            >>= pure . either id (const (succeeded [credentialRevokedDoneText lang label]))
        ActorPolicyAction require ->
            administer
                lang
                session
                ( \env state ->
                    changeApprovalPolicy
                        env
                        state
                        (if require then ApprovalRequired else ApprovalOptional)
                )
                >>= pure
                    . either
                        id
                        ( const
                            ( succeeded
                                [ if require
                                    then policyRequiredDoneText lang
                                    else policyOptionalDoneText lang
                                ]
                            )
                        )
    where
        withSession act =
            openBook keys peer (declaredUser defaultActorName) book
                >>= either (pure . presentActorFailure lang . ActorRefused . NotSaved) \session ->
                    ensureOrganization session
                        >>= either
                            (pure . const (failed (noOrganizationText lang) 1))
                            act


setup :: Language -> OpenBook -> Text -> Bool -> Maybe Text -> Bool -> IO Outcome
setup lang session name withPasskey label requireApproval
    | not (null (actorViews (openedState session))) =
        pure (failed (setupAlreadyText lang) 1)
    | otherwise = do
        result <- runUseCase session (\env state -> registerActor env state name Owner)
        case result of
            Left failure -> pure (presentActorFailure lang (ActorRefused failure))
            Right (session', actor) -> do
                saveDefaultActor (UUID.toText (unId actor))
                let
                    done =
                        [ setupDoneText lang name (displayId actor)
                        , defaultSavedText lang name
                        ]
                if not withPasskey
                    then pure (succeeded done)
                    else
                        addFirstPasskey lang session' actor name (fromMaybe name label) >>= \case
                            Left outcome -> pure outcome
                            Right session'' ->
                                if not requireApproval
                                    then
                                        pure
                                            ( succeeded
                                                (done <> [passkeyAddedText lang (fromMaybe name label)])
                                            )
                                    else
                                        runApprovedUseCase
                                            session''
                                            passkeyOptions
                                            actor
                                            noProof
                                            ( \env state ->
                                                changeApprovalPolicy env state ApprovalRequired
                                            )
                                            >>= pure
                                                . either
                                                    (presentActorFailure lang)
                                                    ( const
                                                        ( succeeded
                                                            ( done
                                                                <> [ passkeyAddedText
                                                                        lang
                                                                        (fromMaybe name label)
                                                                   , policyRequiredDoneText lang
                                                                   ]
                                                            )
                                                        )
                                                    )
    where
        unId (Id uuid) = uuid


-- | 最初のパスキーを登録し、所有の証明とともに足す（AU12・AU13）。
addFirstPasskey
    :: Language -> OpenBook -> ActorId -> Text -> Text -> IO (Either Outcome OpenBook)
addFirstPasskey lang session actor name label =
    case membershipOrganization (bookMembership (openedState session)) of
        Nothing -> pure (Left (failed (noOrganizationText lang) 1))
        Just org -> do
            registered <- registerPasskey passkeyOptions org actor name label
            case registered of
                Left failure ->
                    pure (Left (presentActorFailure lang (ActorPasskeyFailed failure)))
                Right (new, stored) -> do
                    let
                        ceremony digest credentials =
                            case credentials of
                                [(_, credential)] ->
                                    fmap
                                        (fmap (: []))
                                        ( authenticateStoredCredential
                                            passkeyOptions
                                            org
                                            digest
                                            actor
                                            credential
                                            stored
                                        )
                                _ -> pure (Left PasskeyCredentialInvalid)
                        session' = session {openedActor = User (Registered actor)}
                    result <-
                        runProofUseCase
                            session'
                            ceremony
                            ( \env state ->
                                addCredential
                                    env
                                    state
                                    actor
                                    new
                            )
                    pure $ case result of
                        Left failure -> Left (presentActorFailure lang failure)
                        Right (session'', _) -> Right session''


invite :: Language -> OpenBook -> InvitationTarget -> IO Outcome
invite lang session target = do
    now <- getCurrentTime
    secret <- newInvitationSecret
    let
        expires = addUTCTime (24 * 60 * 60) now
    result <-
        administer
            lang
            session
            ( \env state ->
                inviteActor env state target expires (hashInvitationSecret secret)
            )
    pure $ case result of
        Left outcome -> outcome
        Right (_, invitation) ->
            case ( membershipOrganization (bookMembership (openedState session))
                 , bookIdentity (openedState session)
                 ) of
                (Just org, Just identity) ->
                    succeeded
                        [ inviteCodeText
                            lang
                            ( encodeActorInviteCode
                                ( ActorInviteCode
                                    org
                                    (bookId identity)
                                    invitation
                                    secret
                                    expires
                                )
                            )
                        ]
                _ -> failed (noOrganizationText lang) 1


join :: Language -> OpenBook -> Text -> Maybe Text -> IO Outcome
join lang session code label = case decodeActorInviteCode code of
    Nothing -> pure (failed (badInviteCodeText lang) 2)
    Just inviteCode
        | Just (actorCodeOrganization inviteCode)
            /= membershipOrganization (bookMembership (openedState session))
            || Just (actorCodeBook inviteCode)
                /= (bookId <$> bookIdentity (openedState session)) ->
            pure (failed (inviteBookMismatchText lang) 1)
        | otherwise -> do
            let
                registry = bookActors (openedState session)
                target =
                    registry
                        >>= findInvitation (actorCodeInvitation inviteCode)
                        <&> invitationTarget
            case target of
                Nothing -> pure (failed (badInviteCodeText lang) 1)
                Just (NewActor name _) -> joinAs name Nothing
                Just (ExistingActor actor) ->
                    joinAs (actorNameOf session actor) (Just actor)
        where
            joinAs name existing = do
                actor <- maybe newActorId pure existing
                registered <-
                    registerPasskey
                        passkeyOptions
                        (actorCodeOrganization inviteCode)
                        actor
                        name
                        (fromMaybe name label)
                case registered of
                    Left failure ->
                        pure (presentActorFailure lang (ActorPasskeyFailed failure))
                    Right (new, stored) -> do
                        let
                            ceremony digest credentials = case credentials of
                                [(_, credential)] ->
                                    fmap
                                        (fmap (: []))
                                        ( authenticateStoredCredential
                                            passkeyOptions
                                            (actorCodeOrganization inviteCode)
                                            digest
                                            actor
                                            credential
                                            stored
                                        )
                                _ -> pure (Left PasskeyCredentialInvalid)
                            session' = session {openedActor = User (Registered actor)}
                        result <-
                            runProofUseCase
                                session'
                                ceremony
                                ( \env state ->
                                    joinActor
                                        env
                                        state
                                        (actorCodeInvitation inviteCode)
                                        (actorCodeSecret inviteCode)
                                        actor
                                        new
                                )
                        case result of
                            Left failure -> pure (presentActorFailure lang failure)
                            Right _ -> do
                                saveDefaultActor (UUID.toText (unId actor))
                                pure (succeeded [joinDoneText lang name])
            unId (Id uuid) = uuid


{- | 管理の操作を実行する。承認必須の方針（と、必須への切替）では
パスキーの承認を通し、失敗したら変更しない。
-}
administer
    :: Language
    -> OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either Outcome (OpenBook, r))
administer lang session useCase = do
    preferred <- fmap (>>= parseId) loadDefaultActor
    let
        required = bookPolicy session == Just ApprovalRequired
    if not required
        then do
            (claim, _) <- currentClaim session preferred
            result <- runUseCase session {openedActor = claim} useCase
            pure $ case result of
                Left failure -> Left (presentActorFailure lang (ActorRefused failure))
                Right done -> Right done
        else case defaultApprover session preferred of
            Nothing -> pure (Left (failed (noApproverText lang) 1))
            Just approver -> do
                result <-
                    runApprovedUseCase session passkeyOptions approver noProof useCase
                pure $ case result of
                    Left failure -> Left (presentActorFailure lang failure)
                    Right done -> Right done


noProof :: ProofCeremony
noProof _ _ = pure (Left PasskeyCredentialInvalid)


runSignIn :: Language -> KeyStore -> UUID -> FilePath -> Maybe Text -> IO Outcome
runSignIn lang keys peer book wanted =
    openBook keys peer (declaredUser defaultActorName) book
        >>= either (pure . presentActorFailure lang . ActorRefused . NotSaved) \session ->
            ensureOrganization session
                >>= either (pure . const (failed (noOrganizationText lang) 1)) \session' -> do
                    preferred <- fmap (>>= parseId) loadDefaultActor
                    let
                        resolved = case wanted of
                            Just text -> resolveActor lang session' text
                            Nothing -> case preferred of
                                Just actor -> Right actor
                                Nothing -> Left (failed (noApproverText lang) 1)
                    case resolved of
                        Left outcome -> pure outcome
                        Right actor -> signIn lang session' actor


signIn :: Language -> OpenBook -> ActorId -> IO Outcome
signIn lang session actor =
    case ( membershipOrganization (bookMembership state)
         , bookIdentity state
         ) of
        (Just org, Just identity) -> do
            now <- getCurrentTime
            sessionId <- newSessionId
            let
                terms =
                    SessionTerms {
                        termsSession = sessionId
                        , termsActor = actor
                        , termsBook = bookId identity
                        , termsPeer = Id (openedPeer session)
                        , termsStartedAt = now
                        , termsExpiresAt = addUTCTime maxSessionLength now
                        , termsEpoch = membershipEpoch (bookMembership state)
                        }
                candidates =
                    filter ((== actor) . fst) (approvalCandidates state)
            if null candidates
                then pure (failed (noApproverText lang) 1)
                else do
                    authenticated <-
                        authenticatePasskey
                            passkeyOptions
                            org
                            (sessionDigest org terms)
                            candidates
                    case authenticated of
                        Left failure ->
                            pure (presentActorFailure lang (ActorPasskeyFailed failure))
                        Right (_, assertion) -> do
                            result <-
                                runUseCase
                                    session {openedActor = User (Registered actor)}
                                    (\env state' -> signInActor env state' terms assertion)
                            case result of
                                Left failure ->
                                    pure
                                        ( presentActorFailure
                                            lang
                                            (ActorRefused failure)
                                        )
                                Right _ -> do
                                    saveLocalSession
                                        (openedRoot session)
                                        ( LocalSession
                                            actor
                                            sessionId
                                            (termsExpiresAt terms)
                                        )
                                    saveDefaultActor (UUID.toText (unId actor))
                                    pure
                                        ( succeeded
                                            [ signInDoneText
                                                lang
                                                (actorNameOf session actor)
                                                (T.pack (iso8601Show (termsExpiresAt terms)))
                                            ]
                                        )
        _ -> pure (failed (noOrganizationText lang) 1)
    where
        state = openedState session
        unId (Id uuid) = uuid


runSignOut :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runSignOut lang keys peer book =
    openBook keys peer (declaredUser defaultActorName) book
        >>= either (pure . presentActorFailure lang . ActorRefused . NotSaved) \session -> do
            local <- loadLocalSession (openedRoot session)
            case local of
                Nothing -> pure (failed (notSignedInText lang) 1)
                Just found -> do
                    result <-
                        runUseCase
                            session {
                                openedActor =
                                    User
                                        ( SignedIn
                                            (localSessionActor found)
                                            (localSessionId found)
                                        )
                                }
                            ( \env state ->
                                signOutActor env state (localSessionId found)
                            )
                    case result of
                        Left failure ->
                            pure (presentActorFailure lang (ActorRefused failure))
                        Right _ -> do
                            clearLocalSession (openedRoot session)
                            pure (succeeded [signOutDoneText lang])


runWhoAmI :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runWhoAmI lang keys peer book =
    openBook keys peer (declaredUser defaultActorName) book
        >>= either (pure . presentActorFailure lang . ActorRefused . NotSaved) \session -> do
            preferred <- fmap (>>= parseId) loadDefaultActor
            (claim, local) <- currentClaim session preferred
            let
                policyLine = case currentPolicy (openedState session) of
                    Just policy -> [whoPolicyText lang (policyText lang policy)]
                    Nothing -> []
                who = case claim of
                    User (SignedIn actor _) ->
                        whoSignedInText
                            lang
                            (actorNameOf session actor)
                            (displayId actor)
                            ( maybe
                                T.empty
                                (T.pack . iso8601Show . localSessionExpiresAt)
                                local
                            )
                    User (Registered actor) ->
                        whoRegisteredText
                            lang
                            (actorNameOf session actor)
                            (displayId actor)
                    User (Declared name) -> whoDeclaredText lang name
                    _ -> whoDeclaredText lang defaultActorName
            pure (succeeded (who : policyLine))


listOutcome :: Language -> OpenBook -> Maybe ActorId -> Outcome
listOutcome lang session wanted =
    presentActors
        lang
        (membershipEpoch (bookMembership (openedState session)))
        (fromMaybe ApprovalOptional (currentPolicy (openedState session)))
        ( filter
            (\actor -> maybe True (== actorViewId actor) wanted)
            (actorViews (openedState session))
        )


actorNameOf :: OpenBook -> ActorId -> Text
actorNameOf session actor =
    maybe (displayId actor) actorViewName $
        listToMaybe'
            [ view
            | view <- actorViews (openedState session)
            , actorViewId view == actor
            ]
    where
        listToMaybe' = \case
            x : _ -> Just x
            [] -> Nothing


credentialOf :: OpenBook -> ActorId -> Text -> Maybe CredentialId
credentialOf session actor label =
    case [ credential
         | view <- actorViews (openedState session)
         , actorViewId view == actor
         , credential <- actorViewCredentials view
         , credentialViewLabel credential == label
         , credentialViewActive credential
         ] of
        [credential] -> Just (credentialViewId credential)
        _ -> Nothing


resolveActor :: Language -> OpenBook -> Text -> Either Outcome ActorId
resolveActor lang session text =
    case filter matches views of
        [view] -> Right (actorViewId view)
        [] -> case resolveId text (map actorViewId views) of
            Resolved actor -> Right actor
            Ambiguous _ -> Left (failed (actorAmbiguousText lang text) 2)
            _ -> Left (failed (actorNotFoundText lang text) 1)
        _ -> Left (failed (actorAmbiguousText lang text) 2)
    where
        views = actorViews (openedState session)
        matches view =
            actorViewName view == text
                || parseId text == Just (actorViewId view)
