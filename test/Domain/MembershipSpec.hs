module Domain.MembershipSpec (spec) where

import Data.ByteString (ByteString)
import Data.Maybe (isJust, isNothing)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, secondsToDiffTime)
import Test.Hspec
import Test.QuickCheck (Gen, checkCoverage, chooseInt, cover, elements, forAll, (.&&.), (===))

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (Reason, mkReason)


uuid :: Int -> UUID.UUID
uuid n = maybe UUID.nil id (UUID.fromString ("00000000-0000-7000-8000-" <> pad (show n)))
    where
        pad s = replicate (12 - length s) '0' <> s


org :: OrganizationId
org = Id (uuid 1)


owner, second, third :: PeerId
owner = Id (uuid 2)
second = Id (uuid 3)
third = Id (uuid 4)


key :: Int -> ByteString
key n = BS.replicate 32 (fromIntegral n)


signing :: Int -> MemberSigningKey
signing n = maybe (error "key") id (mkMemberSigningKey (key n))


exchange :: Int -> MemberExchangeKey
exchange n = maybe (error "key") id (mkMemberExchangeKey (key (100 + n)))


rootKey :: OrganizationRootKey
rootKey = maybe (error "key") id (mkOrganizationRootKey (key 9))


now :: UTCTime
now = UTCTime (fromGregorian 2026 12 17) (secondsToDiffTime 0)


ctx :: PeerId -> MembershipContext
ctx actor = MembershipContext actor now False


secret :: InvitationSecret
secret = maybe (error "secret") id (mkInvitationSecret (BS.replicate 32 7))


inviteId :: InviteId
inviteId = Id (uuid 5)


reason :: Reason
reason = either (error "reason") id (mkReason "紛失")


applyAll :: MembershipState -> [MembershipEvent] -> MembershipState
applyAll = foldl' applyEvent


mustDecide :: MembershipContext -> MembershipCommand -> MembershipState -> [MembershipEvent]
mustDecide c cmd state = case decide c cmd state of
    Right events -> events
    Left errors -> error (show errors)


founded :: MembershipState
founded =
    applyAll
        emptyMembership
        ( mustDecide
            (ctx owner)
            (CreateOrganization org rootKey owner (signing 1) (exchange 1))
            emptyMembership
        )


invited :: MembershipState
invited =
    applyAll
        founded
        ( mustDecide
            (ctx owner)
            (InvitePeer inviteId (addUTCTime 900 now) (hashInvitationSecret secret))
            founded
        )


joined :: MembershipState
joined =
    applyAll
        invited
        ( mustDecide
            (ctx owner)
            (AddPeer inviteId secret second (signing 2) (exchange 2) Bookkeeper)
            invited
        )


-- | P-21 の入力：役割・役割変更・再登録の有無と、判定する Tx の Epoch・端末。
data MembershipShape = MembershipShape {
    shapeRole :: MemberRole
    , shapeChangeRole :: Bool
    , shapeRejoin :: Bool
    , shapeEpoch :: Int
    , shapePeer :: Int
    }
    deriving stock Show


membershipShape :: Gen MembershipShape
membershipShape =
    MembershipShape
        <$> elements [Owner, Bookkeeper, Viewer]
        <*> elements [False, True]
        <*> elements [False, True]
        <*> chooseInt (0, 7)
        <*> elements [0, 0, 0, 1, 2]


spec :: Spec
spec = describe "Membership (6.22)" do
    it "FR-MEM-001 creates the organization with the first device as Owner at epoch 1" do
        membershipOrganization founded `shouldBe` Just org
        membershipEpoch founded `shouldBe` Epoch 1
        fmap memberRole (currentMember owner founded) `shouldBe` Just Owner
        hasPermissionAt owner ManageMembership (Epoch 1) founded `shouldBe` True

    it "MB2 rejects creating the organization for another device or twice" do
        decide (ctx second) (CreateOrganization org rootKey owner (signing 1) (exchange 1)) emptyMembership
            `shouldSatisfy` isLeft'
        decide (ctx owner) (CreateOrganization org rootKey owner (signing 1) (exchange 1)) founded
            `shouldSatisfy` isLeft'

    it "FR-MEM-001 adds a peer only through an unused, unexpired invitation with the secret" do
        membershipEpoch joined `shouldBe` Epoch 2
        fmap memberRole (currentMember second joined) `shouldBe` Just Bookkeeper
        validAt second (Epoch 1) joined `shouldSatisfy` isNothing
        validAt second (Epoch 2) joined `shouldSatisfy` isJust
        -- 使用済み招待の再利用
        decide (ctx owner) (AddPeer inviteId secret third (signing 3) (exchange 3) Viewer) joined
            `shouldSatisfy` isLeft'
        -- 秘密の不一致
        let
            wrong = maybe (error "secret") id (mkInvitationSecret (BS.replicate 32 8))
        decide (ctx owner) (AddPeer inviteId wrong second (signing 2) (exchange 2) Viewer) invited
            `shouldSatisfy` isLeft'
        -- 期限切れ
        decide
            (MembershipContext owner (addUTCTime 901 now) False)
            (AddPeer inviteId secret second (signing 2) (exchange 2) Viewer)
            invited
            `shouldSatisfy` isLeft'

    it "invalidates an invitation after five failed attempts (9.10.3)" do
        let
            failOnce s =
                applyAll s (mustDecide (ctx owner) (RecordInvitationFailure inviteId) s)
            after4 = iterate failOnce invited !! 4
            after5 = failOnce after4
        decide (ctx owner) (AddPeer inviteId secret second (signing 2) (exchange 2) Viewer) after4
            `shouldSatisfy` isRight'
        decide (ctx owner) (AddPeer inviteId secret second (signing 2) (exchange 2) Viewer) after5
            `shouldSatisfy` isLeft'

    it "MB2 rejects membership changes by a device without ManageMembership" do
        decide
            (ctx second)
            (InvitePeer (Id (uuid 6)) (addUTCTime 900 now) (hashInvitationSecret secret))
            joined
            `shouldSatisfy` isLeft'
        decide (ctx second) (RevokePeer owner reason 2) joined `shouldSatisfy` isLeft'
        decide (ctx third) (ChangePeerRole second Owner) joined `shouldSatisfy` isLeft'

    it "MB4 rejects membership changes while diverged" do
        decide (MembershipContext owner now True) (RevokePeer second reason 2) joined
            `shouldSatisfy` isLeft'
        decide
            (MembershipContext owner now True)
            (InvitePeer (Id (uuid 6)) (addUTCTime 900 now) (hashInvitationSecret secret))
            joined
            `shouldSatisfy` isLeft'

    it "MB1 keeps at least one active Owner" do
        decide (ctx owner) (RevokePeer owner reason 2) founded `shouldSatisfy` isLeft'
        decide (ctx owner) (ChangePeerRole owner Viewer) founded `shouldSatisfy` isLeft'

    it "FR-MEM-003 accepts records from before revocation and rejects from the revocation epoch" do
        let
            revoked =
                applyAll joined (mustDecide (ctx owner) (RevokePeer second reason 2) joined)
        membershipEpoch revoked `shouldBe` Epoch 3
        validAt second (Epoch 2) revoked `shouldSatisfy` isJust
        validAt second (Epoch 3) revoked `shouldSatisfy` isNothing
        currentMember second revoked `shouldSatisfy` isNothing
        membershipDataKeyVersion revoked `shouldBe` 2

    it "MB3 requires new keys when a revoked device rejoins" do
        let
            revoked =
                applyAll joined (mustDecide (ctx owner) (RevokePeer second reason 2) joined)
            invite2 = Id (uuid 7)
            reinvited =
                applyAll
                    revoked
                    ( mustDecide
                        (ctx owner)
                        (InvitePeer invite2 (addUTCTime 900 now) (hashInvitationSecret secret))
                        revoked
                    )
        decide (ctx owner) (AddPeer invite2 secret second (signing 2) (exchange 9) Viewer) reinvited
            `shouldSatisfy` isLeft'
        decide (ctx owner) (AddPeer invite2 secret second (signing 9) (exchange 2) Viewer) reinvited
            `shouldSatisfy` isLeft'
        let
            rejoined =
                applyAll
                    reinvited
                    ( mustDecide
                        (ctx owner)
                        (AddPeer invite2 secret second (signing 9) (exchange 9) Viewer)
                        reinvited
                    )
        fmap memberRole (currentMember second rejoined) `shouldBe` Just Viewer
        -- 失効前の記録は古い鍵のまま判定できる
        fmap memberSigningKey (validAt second (Epoch 2) rejoined) `shouldBe` Just (signing 2)

    it "rejects duplicate peers and reused keys" do
        decide (ctx owner) (AddPeer inviteId secret owner (signing 5) (exchange 5) Viewer) invited
            `shouldSatisfy` isLeft'
        decide (ctx owner) (AddPeer inviteId secret second (signing 1) (exchange 5) Viewer) invited
            `shouldSatisfy` isLeft'
        decide (ctx owner) (AddPeer inviteId secret second (signing 5) (exchange 1) Viewer) invited
            `shouldSatisfy` isLeft'

    it "changes roles from the next epoch" do
        let
            changed =
                applyAll joined (mustDecide (ctx owner) (ChangePeerRole second Viewer) joined)
        membershipEpoch changed `shouldBe` Epoch 3
        fmap memberRole (validAt second (Epoch 2) changed) `shouldBe` Just Bookkeeper
        fmap memberRole (validAt second (Epoch 3) changed) `shouldBe` Just Viewer
        hasPermissionAt second WriteAccounting (Epoch 2) changed `shouldBe` True
        hasPermissionAt second WriteAccounting (Epoch 3) changed `shouldBe` False

    it "role permissions are least-privilege (FR-MEM-002)" do
        rolePermissions Owner
            `shouldBe` Set.fromList [WriteAccounting, ManageMembership, RetrieveEvidence]
        rolePermissions Bookkeeper `shouldBe` Set.fromList [WriteAccounting, RetrieveEvidence]
        rolePermissions Viewer `shouldBe` Set.fromList [RetrieveEvidence]

    it "rejects short keys and secrets" do
        mkMemberSigningKey (BS.replicate 31 1) `shouldBe` Nothing
        mkMemberExchangeKey (BS.replicate 33 1) `shouldBe` Nothing
        mkInvitationSecret (BS.replicate 31 1) `shouldBe` Nothing

    it "P-21 FR-MEM-003 accepts a Tx exactly in the epochs where its peer was a member" $
        checkCoverage $
            forAll membershipShape \shape ->
                let
                    joinedAs role =
                        applyAll
                            invited
                            ( mustDecide
                                (ctx owner)
                                (AddPeer inviteId secret second (signing 2) (exchange 2) role)
                                invited
                            )
                    changedRole = if shapeRole shape == Viewer then Bookkeeper else Viewer
                    beforeRevoke =
                        if shapeChangeRole shape
                            then
                                applyAll
                                    (joinedAs (shapeRole shape))
                                    ( mustDecide
                                        (ctx owner)
                                        (ChangePeerRole second changedRole)
                                        (joinedAs (shapeRole shape))
                                    )
                            else joinedAs (shapeRole shape)
                    revoked =
                        applyAll beforeRevoke (mustDecide (ctx owner) (RevokePeer second reason 2) beforeRevoke)
                    Epoch revokedAt = membershipEpoch revoked
                    invite2 = Id (uuid 7)
                    reinvited =
                        applyAll
                            revoked
                            ( mustDecide
                                (ctx owner)
                                (InvitePeer invite2 (addUTCTime 900 now) (hashInvitationSecret secret))
                                revoked
                            )
                    rejoined =
                        applyAll
                            reinvited
                            ( mustDecide
                                (ctx owner)
                                (AddPeer invite2 secret second (signing 9) (exchange 9) Viewer)
                                reinvited
                            )
                    Epoch rejoinedAt = membershipEpoch rejoined
                    state = if shapeRejoin shape then rejoined else revoked
                    e = shapeEpoch shape
                    peer = case shapePeer shape of 0 -> second; 1 -> owner; _ -> third
                    inFirstSegment = 2 <= e && e < fromIntegral revokedAt
                    inSecondSegment = shapeRejoin shape && e >= fromIntegral rejoinedAt
                    expectedValid = case shapePeer shape of
                        0 -> inFirstSegment || inSecondSegment
                        1 -> e >= 1
                        _ -> False
                    expectedRole
                        | shapePeer shape == 1 = Owner
                        | inSecondSegment = Viewer
                        | shapeChangeRole shape && e >= 3 = changedRole
                        | otherwise = shapeRole shape
                    member = validAt peer (Epoch (fromIntegral e)) state
                in
                    cover 10 (shapePeer shape == 0 && e < 2) "before grant"
                        $ cover 8 (shapePeer shape == 0 && inFirstSegment) "member before revocation"
                        $ cover
                            10
                            (shapePeer shape == 0 && e >= fromIntegral revokedAt && not inSecondSegment)
                            "at or after revocation"
                        $ cover 8 (shapePeer shape == 0 && inSecondSegment) "rejoined with new keys"
                        $ cover 8 (expectedValid && expectedRole == Viewer) "valid but read-only"
                        $ (isJust member === expectedValid)
                            .&&. (fmap memberRole member === if expectedValid then Just expectedRole else Nothing)
                            .&&. ( hasPermissionAt peer WriteAccounting (Epoch (fromIntegral e)) state
                                    === (expectedValid && expectedRole /= Viewer)
                                 )
                            -- 遅れて届いた失効前の Tx は、再登録後も古い鍵で判定できる
                            .&&. ( if shapeRejoin shape
                                    then fmap memberSigningKey (validAt second (Epoch 2) state) === Just (signing 2)
                                    else True === True
                                 )
    where
        isLeft' = either (const True) (const False)
        isRight' = either (const False) (const True)
