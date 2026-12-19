-- | Membership のユースケース（設計書 6.22、FR-MEM-*）。
module Application.Command.Membership.InvitePeerSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Maybe (fromJust, isJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RecordInvitationFailure (recordInvitationFailure)
import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.Membership.AddPeer (AddPeerRequest (..))
import Application.Port.Membership.ChangePeerRole (ChangePeerRoleRequest (..))
import Application.Port.Membership.InvitePeer (InvitePeerRequest (..), InvitePeerResponse (..))
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RecordInvitationFailure (RecordInvitationFailureRequest (..))
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Book (BookState, bookMembership)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (mkReason)
import Support.AppFixtures (bookCreated, dummyPeer, envOn)

import Application.Command.Membership.ChangePeerRole qualified as ChangeRoleCmd


spec :: Spec
spec = do
    it "FR-MEM-001 招待して追加すると Epoch が進み、招待は再利用できない" do
        state <- bookCreated
        membershipEpoch (bookMembership state) `shouldBe` Epoch 1
        isJust (currentMember dummyPeer (bookMembership state)) `shouldBe` True
        invited <- expectRight (invitePeer (envOn 2) state inviteRequest)
        let
            invite = responseInvite (committedResponse invited)
            state' = committedState invited
        added <- expectRight (addPeer (envOn 3) state' (addRequest invite))
        membershipEpoch (bookMembership (committedState added)) `shouldBe` Epoch 2
        isJust (currentMember secondPeer (bookMembership (committedState added))) `shouldBe` True
        addPeer (envOn 4) (committedState added) (addRequest invite) `shouldSatisfy` isLeft
    it "FR-MEM-003 役割変更と失効は次の Epoch から効く" do
        state <- joinedState
        changed <-
            expectRight
                (ChangeRoleCmd.changePeerRole (envOn 5) state (ChangePeerRoleRequest secondPeer Viewer))
        validAt secondPeer (Epoch 2) (bookMembership (committedState changed))
            `shouldSatisfy` maybe False ((== Bookkeeper) . memberRole)
        validAt secondPeer (Epoch 3) (bookMembership (committedState changed))
            `shouldSatisfy` maybe False ((== Viewer) . memberRole)
        revoked <-
            expectRight
                ( revokePeer
                    (envOn 6)
                    (committedState changed)
                    (RevokePeerRequest secondPeer reason 2)
                )
        validAt secondPeer (Epoch 3) (bookMembership (committedState revoked)) `shouldSatisfy` isJust
        validAt secondPeer (Epoch 4) (bookMembership (committedState revoked)) `shouldBe` Nothing
        membershipDataKeyVersion (bookMembership (committedState revoked)) `shouldBe` 2
    it "FR-MEM-002 最後の Owner は失効も降格もできない" do
        state <- bookCreated
        revokePeer (envOn 2) state (RevokePeerRequest dummyPeer reason 2) `shouldSatisfy` isLeft
        ChangeRoleCmd.changePeerRole (envOn 2) state (ChangePeerRoleRequest dummyPeer Viewer)
            `shouldSatisfy` isLeft
    it "招待の失敗を記録でき、鍵の版の記録は順序を守る" do
        state <- bookCreated
        invited <- expectRight (invitePeer (envOn 2) state inviteRequest)
        failed <-
            expectRight
                ( recordInvitationFailure
                    (envOn 3)
                    (committedState invited)
                    (RecordInvitationFailureRequest (responseInvite (committedResponse invited)))
                )
        recordDataKeyRotation (envOn 4) (committedState failed) (RecordDataKeyRotationRequest 3)
            `shouldSatisfy` isLeft
        rotated <-
            expectRight
                (recordDataKeyRotation (envOn 4) (committedState failed) (RecordDataKeyRotationRequest 2))
        membershipDataKeyVersion (bookMembership (committedState rotated)) `shouldBe` 2
    it "復旧は Root 鍵の署名で新しい Owner を登録し、他の端末を失効させる" do
        state <- joinedState
        let
            membership = bookMembership state
            org = fromJust (membershipOrganization membership)
            signature = rootSignature org (membershipEpoch membership) thirdPeer
        recovered <-
            expectRight
                ( recoverOwner
                    (envOn 9)
                    state
                    (RecoverOwnerRequest thirdPeer (signingKey 6) (exchangeKey 7) signature)
                )
        let
            afterRecovery = bookMembership (committedState recovered)
        currentMember thirdPeer afterRecovery `shouldSatisfy` maybe False ((== Owner) . memberRole)
        currentMember dummyPeer afterRecovery `shouldBe` Nothing
        currentMember secondPeer afterRecovery `shouldBe` Nothing
    it "署名が違う復旧を拒否する" do
        state <- joinedState
        recoverOwner
            (envOn 9)
            state
            (RecoverOwnerRequest thirdPeer (signingKey 6) (exchangeKey 7) (BS.replicate 64 0))
            `shouldSatisfy` isLeft
    where
        isLeft = either (const True) (const False)
        reason = fromJust (either (const Nothing) Just (mkReason "端末の交換"))


joinedState :: IO BookState
joinedState = do
    state <- bookCreated
    invited <- expectRight (invitePeer (envOn 2) state inviteRequest)
    added <-
        expectRight
            (addPeer (envOn 3) (committedState invited) (addRequest (responseInvite (committedResponse invited))))
    pure (committedState added)


expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure


inviteRequest :: InvitePeerRequest
inviteRequest =
    InvitePeerRequest
        (UTCTime (fromGregorian 2027 3 1) (secondsToDiffTime 3600))
        (hashInvitationSecret secret)


addRequest :: InviteId -> AddPeerRequest
addRequest invite =
    AddPeerRequest invite secret secondPeer (signingKey 4) (exchangeKey 5) Bookkeeper


secret :: InvitationSecret
secret = fromJust (mkInvitationSecret (BS.replicate 32 9))


secondPeer, thirdPeer :: PeerId
secondPeer = Id (UUID.fromWords64 0x0196000000007000 0x80000000000000f1)
thirdPeer = Id (UUID.fromWords64 0x0196000000007000 0x80000000000000f2)


signingKey :: Int -> MemberSigningKey
signingKey n = fromJust (mkMemberSigningKey (edPublic n))


exchangeKey :: Int -> MemberExchangeKey
exchangeKey n = fromJust (mkMemberExchangeKey (xPublic n))


edPublic :: Int -> BS.ByteString
edPublic n = case Ed.secretKey (BS.replicate 32 (fromIntegral n)) of
    CryptoPassed key' -> BA.convert (Ed.toPublic key')
    CryptoFailed _ -> error "test key"


xPublic :: Int -> BS.ByteString
xPublic n = case X25519.secretKey (BS.replicate 32 (fromIntegral n)) of
    CryptoPassed key' -> BA.convert (X25519.toPublic key')
    CryptoFailed _ -> error "test key"


rootSignature :: OrganizationId -> Epoch -> PeerId -> BS.ByteString
rootSignature org epoch peer = case Ed.secretKey (BS.replicate 32 3) of
    CryptoPassed key' ->
        BA.convert
            ( Ed.sign
                key'
                (Ed.toPublic key')
                (ownerRecoveryMessage org epoch peer (signingKey 6) (exchangeKey 7))
            )
    CryptoFailed _ -> error "test key"
