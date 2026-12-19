{- | 受信側の本人確認の検証（設計書 6.25.4・6.25.5、9.11.6、AC-100〜106）。

承認の改変・移し替え・停止後の承認・証明の欠落を、祖先の登録簿で拒否する。
本人確認できないときに承認なしで受け付けない。
-}
module Infrastructure.ActorValidationSpec (spec) where

import Data.Aeson (Value)
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, secondsToDiffTime)
import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Actor
    ( ActorEvent (..)
    , ActorRole (..)
    , ApprovalPolicy (..)
    , NewCredential (..)
    , PasskeyEvidence (..)
    , SessionStart (..)
    , SessionTerms (..)
    , mkCredentialId
    , sessionDigest
    )
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book.State
    ( BookState
    , applyEvent
    , emptyBookState
    , recordTransaction
    )
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Digest (sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.ActorValidation
    ( ActorValidationError (..)
    , validateActorTx
    )
import Infrastructure.Codec
    ( TxBody (..)
    , approvalDigest
    , decodeTxBody
    , encodeTxBodyWithProofs
    , proofDigest
    )
import Support.Fixtures (mkId)
import Support.PasskeyFixture
    ( makeEvidence
    , makeEvidenceFor
    , otherScalar
    , publicKeyFor
    , testCredentialId
    , testPublicKey
    )

import Domain.Actor qualified


org :: Domain.Actor.OrganizationId
org = mkId 100


book :: Domain.Actor.BookId
book = mkId 101


peer :: Domain.Actor.PeerId
peer = mkId 1


alice :: Domain.Actor.ActorId
alice = mkId 10


bob :: Domain.Actor.ActorId
bob = mkId 11


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)


header :: Actor -> TxHeader
header actor =
    TxHeader {
        txBook = book
        , txId = mkId 2000
        , txLink = Follows (mkId 1999)
        , txActor = actor
        , txRecordedAt = t0
        }


organization :: DomainEvent
organization =
    MembershipEvent
        ( OrganizationCreated
            org
            (fromJust (mkOrganizationRootKey (BS.replicate 32 7)))
            peer
            (fromJust (mkMemberSigningKey (BS.replicate 32 8)))
            (fromJust (mkMemberExchangeKey (BS.replicate 32 9)))
        )


applyTx :: Int -> [DomainEvent] -> BookState -> BookState
applyTx n events state =
    recordTransaction
        (header (declaredUser "owner")) {txId = mkId n}
        (foldl applyEvent state events)


withOrg :: BookState
withOrg = applyTx 1000 [organization] emptyBookState


-- | Alice（Owner）を登録した状態。Epoch 2。
withAlice :: BookState
withAlice = applyTx 1001 [ActorEvent (ActorRegistered alice "Alice" Owner)] withOrg


-- | Alice のパスキーを足した状態。Epoch 3 で有効。
withCredential :: BookState
withCredential =
    applyTx
        1002
        [ActorEvent (CredentialAdded alice (NewCredential testCredentialId testPublicKey "phone"))]
        withAlice


-- | 承認を必須にした状態。Epoch 4 で方針が効く。
approvalRequired :: BookState
approvalRequired =
    applyTx 1003 [ActorEvent (ApprovalPolicyChanged ApprovalRequired)] withCredential


peerInvite :: DomainEvent
peerInvite =
    MembershipEvent
        (PeerInvited (mkId 300) (mkId 2) (addUTCTime 3600 t0) (sha256 "invite"))


bodyOf :: Epoch -> Actor -> [DomainEvent] -> [PasskeyEvidence] -> (Value, TxBody)
bodyOf epoch actor events proofs =
    case encodeTxBodyWithProofs (const (Just (sha256 "parent"))) peerUuid epoch (header actor) events proofs of
        Left err -> error (show err)
        Right value -> case decodeTxBody value of
            Left err -> error err
            Right body -> (value, body)
    where
        Id peerUuid = peer


dummyEvidence :: PasskeyEvidence
dummyEvidence = PasskeyEvidence testCredentialId "a" "c" "s"


-- | 承認の証拠を作って、承認済みの主体の Tx を組み立てる。
approvedTx :: Epoch -> [DomainEvent] -> IO (Value, TxBody)
approvedTx epoch events = do
    let
        (draft, _) = bodyOf epoch (User (Approved alice dummyEvidence)) events []
    evidence <- makeEvidence org (approvalDigest draft) True
    pure (bodyOf epoch (User (Approved alice evidence)) events [])


spec :: Spec
spec = describe "受信側の本人確認の検証（6.25.4 9.11.6 T12-04）" $ do
    it "承認必須の操作は、正しい承認があれば受け付ける" $ do
        (value, body) <- approvedTx (Epoch 4) [peerInvite]
        validateActorTx approvalRequired value body `shouldBe` Right ()

    it "承認必須の操作は、承認がなければ拒否する（AU5・AU11）" $ do
        let
            (value, body) = bodyOf (Epoch 4) (declaredUser "owner") [peerInvite] []
        validateActorTx approvalRequired value body `shouldBe` Left MissingApproval
        let
            (value2, body2) = bodyOf (Epoch 4) (User (Registered alice)) [peerInvite] []
        validateActorTx approvalRequired value2 body2 `shouldBe` Left MissingApproval

    it "承認の改変・別の Tx への移し替えは拒否する（AU3）" $ do
        (value, body) <- approvedTx (Epoch 4) [peerInvite]
        let
            tampered = case txActor (bodyHeader body) of
                User (Approved a evidence) ->
                    User
                        ( Approved
                            a
                            evidence {
                                evidenceSignature =
                                    BS.map (+ 1) (evidenceSignature evidence)
                                }
                        )
                other -> other
            (value2, body2) = bodyOf (Epoch 4) tampered [peerInvite] []
        validateActorTx approvalRequired value2 body2 `shouldBe` Left InvalidApproval
        -- 別の操作へ移し替える
        let
            otherInvite =
                MembershipEvent
                    (PeerInvited (mkId 301) (mkId 3) (addUTCTime 3600 t0) (sha256 "invite"))
            (value3, body3) =
                bodyOf (Epoch 4) (txActor (bodyHeader body)) [otherInvite] []
        validateActorTx approvalRequired value3 body3 `shouldBe` Left InvalidApproval
        value `shouldSatisfy` const True

    it "通常の記録は承認必須でも名乗りで受け付ける" $ do
        let
            (value, body) = bodyOf (Epoch 4) (declaredUser "owner") [] []
        validateActorTx approvalRequired value body `shouldBe` Right ()

    it "知らない利用者の登録主体は拒否する" $ do
        let
            (value, body) = bodyOf (Epoch 4) (User (Registered bob)) [] []
        validateActorTx approvalRequired value body
            `shouldSatisfy` either (const True) (const False)

    it "所有の証明がなければパスキーを足せない（AU12）" $ do
        let
            new = NewCredential testCredentialId testPublicKey "phone"
            (value, body) =
                bodyOf
                    (Epoch 2)
                    (User (Registered alice))
                    [ActorEvent (CredentialAdded alice new)]
                    []
        validateActorTx withAlice value body `shouldBe` Left InvalidCredentialProof

    it "所有の証明があれば最初のパスキーを足せる" $ do
        let
            new = NewCredential testCredentialId testPublicKey "phone"
            events = [ActorEvent (CredentialAdded alice new)]
            (draft, _) = bodyOf (Epoch 2) (User (Registered alice)) events []
        proof <- makeEvidence org (proofDigest draft) True
        let
            (value, body) = bodyOf (Epoch 2) (User (Registered alice)) events [proof]
        validateActorTx withAlice value body `shouldBe` Right ()

    it "既にパスキーがある利用者への追加は、証明だけでは足りない（AU13）" $ do
        let
            secondId = fromJust (mkCredentialId "second-credential")
            new = NewCredential secondId (publicKeyFor otherScalar) "tablet"
            events = [ActorEvent (CredentialAdded alice new)]
            (draft, _) = bodyOf (Epoch 3) (User (Registered alice)) events []
        proof <-
            makeEvidenceFor
                otherScalar
                secondId
                org
                (proofDigest draft)
                True
        let
            (value, body) = bodyOf (Epoch 3) (User (Registered alice)) events [proof]
        validateActorTx withCredential value body
            `shouldSatisfy` either (const True) (const False)

    it "余分な所有の証明は拒否する" $ do
        let
            (value, body) = bodyOf (Epoch 4) (declaredUser "owner") [] [dummyEvidence]
        validateActorTx approvalRequired value body `shouldBe` Left InvalidCredentialProof

    it "サインイン中の主体は、祖先のセッションで確かめる（AU10）" $ do
        let
            terms =
                SessionTerms {
                    termsSession = mkId 50
                    , termsActor = alice
                    , termsBook = book
                    , termsPeer = peer
                    , termsStartedAt = t0
                    , termsExpiresAt = addUTCTime 3600 t0
                    , termsEpoch = Epoch 3
                    }
        evidence <- makeEvidence org (sessionDigest org terms) True
        let
            signedIn =
                applyTx
                    1004
                    [ActorEvent (ActorSignedIn (SessionStart terms evidence))]
                    withCredential
            (value, body) =
                bodyOf (Epoch 3) (User (SignedIn alice (mkId 50))) [] []
        validateActorTx signedIn value body `shouldBe` Right ()
        -- サインアウトの後は拒否する
        let
            signedOut =
                applyTx 1005 [ActorEvent (ActorSignedOut (mkId 50))] signedIn
        validateActorTx signedOut value body `shouldBe` Left InvalidSession

    it "組織の前の主体の段は名乗りだけ受け付ける" $ do
        let
            (value, body) = bodyOf (Epoch 1) (declaredUser "owner") [] []
        validateActorTx emptyBookState value body `shouldBe` Right ()
        let
            (value2, body2) = bodyOf (Epoch 1) (User (Registered alice)) [] []
        validateActorTx emptyBookState value2 body2
            `shouldSatisfy` either (const True) (const False)
