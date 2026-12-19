{- | 利用者の本人確認（6.25.8・6.25.10、DEC-036）。hasskey を使う唯一の入口。

組織の RP ID は組織の識別子から導く（6.25.1）。正本にある識別子なので、
すべての端末が同じ値を得る。hasskey の realm ファイルは使わない。

本人確認の通信は hushway に担わせない。鍵と判断を Haskell の外に出さないためである。
検証の結果は 'PasskeyAssertion' という事実としてドメインに渡し、
作れるのは署名を実際に検証したここだけである。
-}
module Infrastructure.Passkey
    ( organizationRPId
    , PasskeyFailure (..)
    , digestChallenge
    , storedCredentialFor
    , newCredentialFrom
    , verifyEvidenceAssertion
    , verifyApprovalEvidence
    , verifyProofAssertions
    , registerPasskey
    , authenticatePasskey
    , authenticateStoredCredential
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Hasskey
    ( AssertionEvidence (..)
    , HasskeyError
    , Options
    , RPId
    , RealmError
    , StoredCredential (..)
    , User (..)
    , authenticateChallenge
    , es256KeyBytes
    , es256KeyFromBytes
    , mkLocalRealm
    , realmRPId
    , register
    , verifiedCredential
    , verifyEvidence
    )

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Actor.Approval (ApprovedBy, PasskeyAssertion, verifyApproval)
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Actor.Registry
    ( ActorCredential
    , ActorError (..)
    , ActorId
    , ApprovalFlaw (..)
    , CredentialId
    , NewCredential (..)
    , OrganizationId
    , PasskeyEvidence (..)
    , PasskeyPublicKey
    , credentialId
    , credentialIdBytes
    , credentialKey
    , findCredentials
    , mkCredentialId
    , mkPasskeyPublicKey
    , passkeyPublicKeyBytes
    )
import Domain.Shared.Digest (Digest, HashPurpose (..), digestHex)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..))

import Domain.Actor.Registry qualified as Registry


-- | @owl.\<組織 ID\>.hasskey.invalid@
organizationRPId :: UUID -> Either RealmError RPId
organizationRPId = fmap realmRPId . mkLocalRealm "owl" . UUID.toText


{- | 本人確認ができなかった理由。承認が必要な操作は、これで省かずに拒否する（AU5）。

QR コードの内容（bearer secret）は含めない。
-}
data PasskeyFailure
    = -- | スマートフォンとの確認が完了しなかった（E-ACT-002）
      PasskeyUnavailable HasskeyError
    | -- | 登録簿の鍵が使えない・登録結果が不正
      PasskeyCredentialInvalid
    deriving stock Show


-- | ダイジェストの生の 32 バイト（hasskey のチャレンジ）。
digestChallenge :: Digest p -> ByteString
digestChallenge = hexDecode . TE.encodeUtf8 . digestHex
    where
        hexDecode bytes = BS.pack (go (BS.unpack bytes))
            where
                go (a : b : rest) = value a * 16 + value b : go rest
                go _ = []
                value c
                    | 48 <= c && c <= 57 = c - 48
                    | 97 <= c && c <= 102 = c - 87
                    | otherwise = c - 55


-- | 登録簿のパスキーを hasskey の形にする。ユーザーハンドルは Actor ID のバイト列。
storedCredentialFor
    :: OrganizationId -> ActorId -> ActorCredential -> Maybe StoredCredential
storedCredentialFor org actor credential = do
    rpId <- either (const Nothing) Just (organizationRPId (uuidOf org))
    key <- es256KeyFromBytes (BS.drop 1 (passkeyPublicKeyBytes (credentialKey credential)))
    pure
        StoredCredential {
            storedRPId = rpId
            , storedCredentialId = credentialIdBytes (credentialId credential)
            , storedKey = key
            , storedUserId = Just (uuidBytes actor)
            }
    where
        uuidOf (Id uuid) = uuid
        uuidBytes (Id uuid) = LBS.toStrict (UUID.toByteString uuid)


-- | 登録の結果を、記録する新しいパスキーにする。所有の証明は別に要る（AU12）。
newCredentialFrom :: Text -> StoredCredential -> Maybe NewCredential
newCredentialFrom label stored = do
    credential <- mkCredentialId (storedCredentialId stored)
    key <- mkPasskeyPublicKey (BS.cons 0x04 (es256KeyBytes (storedKey stored)))
    if T.null (T.strip label)
        then Nothing
        else Just (NewCredential credential key (T.strip label))


{- | 記録に残した証拠を検証し、事実にする。

RP ID・client data・UP・UV・署名の検証は hasskey の 'verifyEvidence' が行う。
credential ID が期待と違う証拠は受け付けない。
-}
verifyEvidenceAssertion
    :: OrganizationId
    -> Digest p
    -> ActorId
    -> CredentialId
    -> PasskeyPublicKey
    -> PasskeyEvidence
    -> Maybe (PasskeyAssertion p)
verifyEvidenceAssertion org digest actor credential key evidence
    | evidenceCredential evidence /= credential = Nothing
    | otherwise = do
        rpId <- either (const Nothing) Just (organizationRPId (uuidOf org))
        es256 <- es256KeyFromBytes (BS.drop 1 (passkeyPublicKeyBytes key))
        let
            stored =
                StoredCredential {
                    storedRPId = rpId
                    , storedCredentialId = credentialIdBytes credential
                    , storedKey = es256
                    , storedUserId = Just (uuidBytes actor)
                    }
            PasskeyEvidence _ authData clientData signature = evidence
            kept =
                AssertionEvidence
                    (credentialIdBytes (evidenceCredential evidence))
                    authData
                    clientData
                    signature
        verified <-
            either
                (const Nothing)
                Just
                (verifyEvidence stored (digestChallenge digest) kept)
        if storedCredentialId (verifiedCredential verified) == credentialIdBytes credential
            then
                Just
                    ( PasskeyAssertion
                        org
                        key
                        digest
                        True
                        evidence
                    )
            else Nothing
    where
        uuidOf (Id uuid) = uuid
        uuidBytes (Id uuid) = LBS.toStrict (UUID.toByteString uuid)


{- | Tx の承認の証拠を、Tx の Epoch の登録簿で検証する（6.25.4）。

署名の検証に失敗した証拠は、承認として数えない。
-}
verifyApprovalEvidence
    :: Registry.ActorRegistry
    -> Epoch
    -> Digest 'ApprovalPurpose
    -> ActorId
    -> PasskeyEvidence
    -> Either [ActorError] ApprovedBy
verifyApprovalEvidence registry epoch digest actor evidence =
    case Registry.findActor actor registry of
        Nothing -> Left [UnknownActor actor]
        Just found ->
            case filter ((== evidenceCredential evidence) . credentialId) (findCredentials found) of
                [credential] ->
                    case verifyEvidenceAssertion
                        (Registry.registryOrganization registry)
                        digest
                        actor
                        (credentialId credential)
                        (credentialKey credential)
                        evidence of
                        Just assertion -> verifyApproval registry epoch digest actor assertion
                        Nothing -> Left [ApprovalInvalid SignatureInvalid]
                _ -> Left [UnknownCredential (evidenceCredential evidence)]


{- | 足すパスキーの所有の証明を、同じ Tx の公開鍵で検証する（AU12）。

検証できた証明だけを事実として返す。証明は権限に数えない。
-}
verifyProofAssertions
    :: OrganizationId
    -> Digest 'CredentialProofPurpose
    -> [(ActorId, NewCredential)]
    -> [PasskeyEvidence]
    -> [PasskeyAssertion 'CredentialProofPurpose]
verifyProofAssertions org digest newCredentials proofs =
    [ assertion
    | (actor, new) <- newCredentials
    , proof <- proofs
    , Just assertion <-
        [ verifyEvidenceAssertion
            org
            digest
            actor
            (newCredentialId new)
            (newCredentialKey new)
            proof
        ]
    ]


{- | スマートフォンでパスキーを登録する。

登録だけでは所有の証明にならない。続けて 'authenticatePasskey' で
登録の Tx の ProofDigest に対する証明を得てから確定すること（6.25.8）。
-}
registerPasskey
    :: Options
    -> OrganizationId
    -> ActorId
    -> Text
    -- ^ 表示名
    -> Text
    -- ^ パスキーのラベル
    -> IO (Either PasskeyFailure (NewCredential, StoredCredential))
registerPasskey options org actor displayName label =
    case organizationRPId (uuidOf org) of
        Left _ -> pure (Left PasskeyCredentialInvalid)
        Right rpId -> do
            result <-
                register
                    options
                    rpId
                    "OWL"
                    User {
                        userId = uuidBytes actor
                        , userName = displayName
                        , userDisplayName = displayName
                        }
            pure $ case result of
                Left failure -> Left (PasskeyUnavailable failure)
                Right stored -> case newCredentialFrom label stored of
                    Just new -> Right (new, stored)
                    Nothing -> Left PasskeyCredentialInvalid
    where
        uuidOf (Id uuid) = uuid
        uuidBytes (Id uuid) = LBS.toStrict (UUID.toByteString uuid)


{- | スマートフォンで本人確認し、チャレンジに対する証拠を得る。

利用者の特定は credential ID から登録簿を引いて行う。assertion が主張する
ユーザーハンドルは特定に使わない（6.25.10）。
-}
authenticatePasskey
    :: Options
    -> OrganizationId
    -> Digest p
    -> [(ActorId, ActorCredential)]
    -> IO (Either PasskeyFailure (ActorId, PasskeyAssertion p))
authenticatePasskey options org digest candidates =
    case organizationRPId (uuidOf org) of
        Left _ -> pure (Left PasskeyCredentialInvalid)
        Right rpId ->
            case traverse storedOf candidates of
                Nothing -> pure (Left PasskeyCredentialInvalid)
                Just storedCredentials -> do
                    result <-
                        authenticateChallenge
                            options
                            rpId
                            (digestChallenge digest)
                            storedCredentials
                    pure $ case result of
                        Left failure -> Left (PasskeyUnavailable failure)
                        Right (verified, AssertionEvidence _ authData clientData signature) ->
                            case [ (actor, credential)
                                 | (actor, credential) <- candidates
                                 , credentialIdBytes (credentialId credential)
                                    == storedCredentialId (verifiedCredential verified)
                                 ] of
                                [(actor, credential)] ->
                                    let
                                        evidence =
                                            PasskeyEvidence
                                                (credentialId credential)
                                                authData
                                                clientData
                                                signature
                                    in
                                        case verifyEvidenceAssertion
                                            org
                                            digest
                                            actor
                                            (credentialId credential)
                                            (credentialKey credential)
                                            evidence of
                                            Just assertion -> Right (actor, assertion)
                                            Nothing -> Left PasskeyCredentialInvalid
                                _ -> Left PasskeyCredentialInvalid
    where
        uuidOf (Id uuid) = uuid
        storedOf (actor, credential) = storedCredentialFor org actor credential


{- | 登録したばかりのパスキーで、チャレンジに対する証拠を得る（所有の証明、AU12）。

登録簿にはまだないので、登録の結果の 'StoredCredential' で認証し、
証拠は同じ Tx に書く公開鍵で検証し直す。
-}
authenticateStoredCredential
    :: Options
    -> OrganizationId
    -> Digest p
    -> ActorId
    -> NewCredential
    -> StoredCredential
    -> IO (Either PasskeyFailure PasskeyEvidence)
authenticateStoredCredential options org digest actor new stored =
    case organizationRPId (uuidOf org) of
        Left _ -> pure (Left PasskeyCredentialInvalid)
        Right rpId -> do
            result <-
                authenticateChallenge options rpId (digestChallenge digest) [stored]
            pure $ case result of
                Left failure -> Left (PasskeyUnavailable failure)
                Right (verified, AssertionEvidence _ authData clientData signature)
                    | storedCredentialId (verifiedCredential verified)
                        /= credentialIdBytes (newCredentialId new) ->
                        Left PasskeyCredentialInvalid
                    | otherwise ->
                        let
                            evidence =
                                PasskeyEvidence
                                    (newCredentialId new)
                                    authData
                                    clientData
                                    signature
                        in
                            case verifyEvidenceAssertion
                                org
                                digest
                                actor
                                (newCredentialId new)
                                (newCredentialKey new)
                                evidence of
                                Just _ -> Right evidence
                                Nothing -> Left PasskeyCredentialInvalid
    where
        uuidOf (Id uuid) = uuid
