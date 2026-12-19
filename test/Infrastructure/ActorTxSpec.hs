{- | 主体（ActorClaim）と所有の証明の Tx 形式（設計書 6.25.2、Phase 12 T12-04）。

名乗り（Declared）は従来の形式のまま保存し、既存の Tx の正規形を変えない。
承認・所有の証明のダイジェストは、証拠そのものを除いた Tx 全体を対象にする。
-}
module Infrastructure.ActorTxSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.UUID.Types qualified

import Domain.Actor
    ( ActorEvent (..)
    , ActorRole (..)
    , ApprovalPolicy (..)
    , InvitationTarget (..)
    , NewCredential (..)
    , SessionStart (..)
    , SessionTerms (..)
    , hashInvitationSecret
    , mkInvitationSecret
    , mkPasskeyPublicKey
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (PasskeyEvidence (..), mkCredentialId)
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Reason (mkReason)
import Infrastructure.Codec
    ( TxBody (..)
    , approvalDigest
    , decodeTxBody
    , encodeTxBodyWithProofs
    , fromStored
    , proofDigest
    , toStored
    )
import Support.Fixtures (mkId)

import Domain.Actor qualified
import Domain.Shared.Id qualified


alice :: Domain.Actor.ActorId
alice = mkId 10


session :: Domain.Actor.SessionId
session = mkId 50


book :: Domain.Actor.BookId
book = mkId 101


peerUuid :: Data.UUID.Types.UUID
peerUuid = case mkId 1 of
    Domain.Shared.Id.Id uuid -> uuid


evidence :: PasskeyEvidence
evidence =
    PasskeyEvidence
        (fromJust (mkCredentialId "cred-1"))
        "auth-data"
        "client-data"
        "signature"


headerWith :: Actor -> TxHeader
headerWith actor =
    TxHeader {
        txBook = book
        , txId = mkId 1000
        , txLink = Genesis
        , txActor = actor
        , txRecordedAt = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)
        }


bodyWith :: Actor -> [PasskeyEvidence] -> Value
bodyWith actor proofs =
    either (error . show) id $
        encodeTxBodyWithProofs (const Nothing) peerUuid (Epoch 2) (headerWith actor) [] proofs


spec :: Spec
spec = describe "主体と所有の証明の Tx 形式（6.25.2 T12-04）" $ do
    it "名乗りは従来の形式で保存し、従来の形式から読める" $ do
        toStored (declaredUser "owner")
            `shouldBe` object ["tag" .= ("User" :: String), "contents" .= ("owner" :: String)]
        parseMaybe fromStored (object ["tag" .= ("User" :: String), "contents" .= ("owner" :: String)])
            `shouldBe` Just (declaredUser "owner")

    it "登録・サインイン・承認の主体が往復する" $ do
        mapM_
            ( \claim ->
                parseMaybe fromStored (toStored (User claim)) `shouldBe` Just (User claim)
            )
            [ Registered alice
            , SignedIn alice session
            , Approved alice evidence
            ]

    it "所有の証明は credentialProofs に保存し、無いときは欄を持たない" $ do
        let
            withProofs = bodyWith (User (Registered alice)) [evidence]
            without = bodyWith (User (Registered alice)) []
        case decodeTxBody withProofs of
            Right body -> bodyCredentialProofs body `shouldBe` [evidence]
            Left err -> expectationFailure err
        case without of
            Object fields -> KeyMap.lookup "credentialProofs" fields `shouldBe` Nothing
            _ -> expectationFailure "object body"

    it "承認のダイジェストは証拠を除いた Tx 全体で決まる" $ do
        let
            approved = bodyWith (User (Approved alice evidence)) []
            otherEvidence =
                bodyWith
                    (User (Approved alice evidence {evidenceSignature = "other"}))
                    []
            registered = bodyWith (User (Registered alice)) []
        approvalDigest approved `shouldBe` approvalDigest otherEvidence
        approvalDigest approved `shouldBe` approvalDigest registered

    it "所有の証明のダイジェストは承認と証明そのものを除く" $ do
        let
            base = bodyWith (User (Registered alice)) [evidence]
            otherProof = bodyWith (User (Registered alice)) [evidence {evidenceSignature = "x"}]
            approved = bodyWith (User (Approved alice evidence)) [evidence]
        proofDigest base `shouldBe` proofDigest otherProof
        proofDigest base `shouldBe` proofDigest approved
        -- 承認のダイジェストには所有の証明が含まれる
        approvalDigest base `shouldNotBe` approvalDigest otherProof

    it "利用者のイベントがすべて Tx の符号化を往復する" $ do
        let
            credential =
                NewCredential
                    (fromJust (mkCredentialId "cred-1"))
                    (fromJust (mkPasskeyPublicKey (BS.cons 4 (BS.replicate 64 7))))
                    "phone"
            secret = fromJust (mkInvitationSecret (BS.replicate 32 9))
            reason = either (error . show) id (mkReason "理由")
            terms =
                SessionTerms {
                    termsSession = session
                    , termsActor = alice
                    , termsBook = book
                    , termsPeer = mkId 1
                    , termsStartedAt = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)
                    , termsExpiresAt = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 39600)
                    , termsEpoch = Epoch 2
                    }
            events =
                map
                    ActorEvent
                    [ ActorRegistered alice "Alice" Owner
                    , ActorRoleChanged alice Member
                    , ActorRetired alice reason
                    , CredentialAdded alice credential
                    , CredentialRevoked alice (fromJust (mkCredentialId "cred-1")) reason
                    , ApprovalPolicyChanged ApprovalRequired
                    , ActorCredentialsReset alice [fromJust (mkCredentialId "cred-1")]
                    , ActorInvited
                        (mkId 60)
                        (NewActor "Bob" Member)
                        (hashInvitationSecret secret)
                        (UTCTime (fromGregorian 2026 6 2) (secondsToDiffTime 36000))
                    , ActorJoined (mkId 60) secret
                    , ActorSignedIn (SessionStart terms evidence)
                    , ActorSignedOut session
                    ]
            encoded =
                either (error . show) id $
                    encodeTxBodyWithProofs
                        (const Nothing)
                        peerUuid
                        (Epoch 2)
                        (headerWith (User (Registered alice)))
                        events
                        []
        case decodeTxBody encoded of
            Right body -> bodyEvents body `shouldBe` events
            Left err -> expectationFailure err
