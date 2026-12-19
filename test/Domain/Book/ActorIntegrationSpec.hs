{- | ActorRegistry の帳簿への統合（設計書 6.25.1、Phase 12 T12-04）。

利用者の登録簿は Membership と同じ組織・同じ Epoch を共有する。
利用者の変更を含む Tx は Epoch を一度だけ進め、変更は次の Epoch から効く。
サインイン・サインアウトは権限の構成を変えないので Epoch を進めない。
-}
module Domain.Book.ActorIntegrationSpec (spec) where

import Data.Maybe (fromJust, isJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Data.ByteString qualified as BS

import Domain.Actor
    ( ActorEvent (..)
    , ActorRole (..)
    , ApprovalPolicy (..)
    , PasskeyEvidence (..)
    , SessionStart (..)
    , SessionTerms (..)
    , findActor
    , mkCredentialId
    , policyAt
    , roleAt
    )
import Domain.Book.State
    ( BookState
    , applyEvent
    , bookActors
    , bookMembership
    , emptyBookState
    , recordTransaction
    )
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..), isBookWide)
import Domain.Membership
    ( MembershipEvent (..)
    , membershipEpoch
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Support.Fixtures (mkId)

import Domain.Actor qualified


org :: Domain.Actor.OrganizationId
org = mkId 100


book :: Domain.Actor.BookId
book = mkId 101


peer :: Domain.Actor.PeerId
peer = mkId 1


alice :: Domain.Actor.ActorId
alice = mkId 10


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)


header :: Int -> TxHeader
header n =
    TxHeader {
        txBook = book
        , txId = mkId n
        , txLink = Genesis
        , txActor = declaredUser "owner"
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
applyTx n events state = recordTransaction (header n) (foldl applyEvent state events)


withOrg :: BookState
withOrg = applyTx 1000 [organization] emptyBookState


spec :: Spec
spec = describe "ActorRegistry の帳簿への統合（6.25.1 T12-04）" $ do
    it "組織を作ると利用者の登録簿ができ、Epoch は 1" $ do
        bookActors withOrg `shouldSatisfy` isJust
        membershipEpoch (bookMembership withOrg) `shouldBe` Epoch 1

    it "利用者の登録は Epoch を一度進め、次の Epoch から効く" $ do
        let
            state = applyTx 1001 [ActorEvent (ActorRegistered alice "Alice" Owner)] withOrg
        membershipEpoch (bookMembership state) `shouldBe` Epoch 2
        case bookActors state >>= findActor alice of
            Just actor -> do
                roleAt (Epoch 1) actor `shouldBe` Nothing
                roleAt (Epoch 2) actor `shouldBe` Just Owner
            Nothing -> expectationFailure "actor registered"

    it "一つの Tx の複数の利用者の変更で Epoch は一度だけ進む" $ do
        let
            state =
                applyTx
                    1001
                    [ ActorEvent (ActorRegistered alice "Alice" Owner)
                    , ActorEvent (ApprovalPolicyChanged ApprovalRequired)
                    ]
                    withOrg
        membershipEpoch (bookMembership state) `shouldBe` Epoch 2
        fmap (policyAt (Epoch 2)) (bookActors state) `shouldBe` Just ApprovalRequired
        fmap (policyAt (Epoch 1)) (bookActors state) `shouldBe` Just ApprovalOptional

    it "サインイン・サインアウトは Epoch を進めない" $ do
        let
            terms =
                SessionTerms {
                    termsSession = mkId 50
                    , termsActor = alice
                    , termsBook = book
                    , termsPeer = peer
                    , termsStartedAt = t0
                    , termsExpiresAt = t0
                    , termsEpoch = Epoch 1
                    }
            start = SessionStart terms (PasskeyEvidence (fromJust (mkCredentialId "c")) "a" "c" "s")
            signedIn = applyTx 1001 [ActorEvent (ActorSignedIn start)] withOrg
            signedOut = applyTx 1002 [ActorEvent (ActorSignedOut (mkId 50))] signedIn
        membershipEpoch (bookMembership signedIn) `shouldBe` Epoch 1
        membershipEpoch (bookMembership signedOut) `shouldBe` Epoch 1

    it "利用者の管理は帳簿全体に効くが、サインインは統合の競合にならない" $ do
        isBookWide (ActorEvent (ActorRegistered alice "Alice" Owner)) `shouldBe` True
        isBookWide (ActorEvent (ActorSignedOut (mkId 50))) `shouldBe` False
