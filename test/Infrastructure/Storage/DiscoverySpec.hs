{- | Discovery Lease の告知の署名・検証とローカル保存（設計書 6.21.5、Phase 12 T12-02）。

告知は hushway を不透明なバイト列として通る。受け取った owl が、
担当端末の署名・Membership・組織と帳簿の範囲・保存先の存在を検証してから使う。
検証できない告知は、担当の判定にも保存にも使わない。
-}
module Infrastructure.Storage.DiscoverySpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import Data.Maybe (fromJust, isJust, isNothing)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, secondsToDiffTime)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC

import Domain.Membership
    ( MemberExchangeKey
    , MemberRole (..)
    , MemberSigningKey
    , MembershipState
    , membershipFromSegments
    , mkMemberExchangeKey
    , mkMemberSegment
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Storage.Discovery
    ( DiscoveryLease
    , LeaseScope (..)
    , leaseHolder
    , mkDiscoveryLease
    )
import Infrastructure.Storage.Discovery
    ( loadLeaseAnnouncements
    , recordLeaseAnnouncement
    , signLeaseAnnouncement
    , verifyLeaseAnnouncement
    )
import Support.Fixtures (mkId)
import Support.TempDir (withTempDir)


org :: Id 'KOrganization
org = mkId 100


book :: Id 'KBook
book = mkId 101


storage :: Id 'KStorage
storage = mkId 102


holder, revoked, stranger :: Id 'KPeer
holder = mkId 1
revoked = mkId 2
stranger = mkId 3


holderSeed, revokedSeed, strangerSeed :: ByteString
holderSeed = BS.replicate 32 11
revokedSeed = BS.replicate 32 12
strangerSeed = BS.replicate 32 13


signingOf :: ByteString -> MemberSigningKey
signingOf seed = case Ed.secretKey seed of
    CryptoPassed secret ->
        fromJust (mkMemberSigningKey (BA.convert (Ed.toPublic secret)))
    CryptoFailed _ -> error "seed fixture"


exchangeOf :: Integral a => a -> MemberExchangeKey
exchangeOf seed = fromJust (mkMemberExchangeKey (BS.replicate 32 (fromIntegral seed)))


state :: MembershipState
state =
    membershipFromSegments
        org
        (fromJust (mkOrganizationRootKey (BS.replicate 32 7)))
        (Epoch 3)
        1
        [ mkMemberSegment holder (signingOf holderSeed) (exchangeOf 21) Owner (Epoch 1) Nothing
        , mkMemberSegment
            revoked
            (signingOf revokedSeed)
            (exchangeOf 22)
            Bookkeeper
            (Epoch 1)
            (Just (Epoch 3))
        ]


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)


leaseFor :: Id 'KPeer -> DiscoveryLease
leaseFor who =
    fromJust
        ( mkDiscoveryLease
            (LeaseScope org book storage)
            who
            1
            t0
            (addUTCTime 3600 t0)
        )


verify :: ByteString -> Maybe DiscoveryLease
verify = verifyLeaseAnnouncement state org book (== storage)


spec :: Spec
spec = describe "Discovery Lease の告知（6.21.5 T12-02）" $ do
    it "担当端末の署名がある告知は検証でき、Lease が戻る" $ do
        let
            announcement = fromJust (signLeaseAnnouncement holderSeed (leaseFor holder))
        BS.length announcement `shouldSatisfy` (<= 1024)
        fmap leaseHolder (verify announcement) `shouldBe` Just holder

    it "改変した告知は検証できない" $ do
        let
            announcement = fromJust (signLeaseAnnouncement holderSeed (leaseFor holder))
            tampered = BSC.map (\c -> if c == '1' then '2' else c) announcement
        verify tampered `shouldSatisfy` isNothing

    it "別の鍵で署名した告知は検証できない" $ do
        let
            announcement = fromJust (signLeaseAnnouncement strangerSeed (leaseFor holder))
        verify announcement `shouldSatisfy` isNothing

    it "失効した端末の告知は検証できない" $ do
        let
            announcement = fromJust (signLeaseAnnouncement revokedSeed (leaseFor revoked))
        verify announcement `shouldSatisfy` isNothing

    it "構成員でない端末の告知は検証できない" $ do
        let
            announcement = fromJust (signLeaseAnnouncement strangerSeed (leaseFor stranger))
        verify announcement `shouldSatisfy` isNothing

    it "別の組織・帳簿・保存先の告知は検証できない" $ do
        let
            announcement = fromJust (signLeaseAnnouncement holderSeed (leaseFor holder))
        verifyLeaseAnnouncement state (mkId 200) book (== storage) announcement
            `shouldSatisfy` isNothing
        verifyLeaseAnnouncement state org (mkId 201) (== storage) announcement
            `shouldSatisfy` isNothing
        verifyLeaseAnnouncement state org book (const False) announcement
            `shouldSatisfy` isNothing

    it "壊れた・大きすぎる告知は検証できない" $ do
        verify "" `shouldSatisfy` isNothing
        verify "{}" `shouldSatisfy` isNothing
        verify (BS.replicate 1025 0x61) `shouldSatisfy` isNothing

    it "告知をローカルに保存し、期限切れは落とす" $
        withTempDir $ \root -> do
            createDirectoryIfMissing True (root </> ".owl" </> "state")
            let
                announcement = fromJust (signLeaseAnnouncement holderSeed (leaseFor holder))
            kept <- recordLeaseAnnouncement root t0 announcement
            kept `shouldBe` [announcement]
            loaded <- loadLeaseAnnouncements root
            loaded `shouldBe` [announcement]
            -- 同じ告知を重ねて保存しない
            again <- recordLeaseAnnouncement root t0 announcement
            again `shouldBe` [announcement]
            -- 期限が切れたら落とす
            expired <- recordLeaseAnnouncement root (addUTCTime 7200 t0) announcement
            expired `shouldBe` []

    it "壊れた保存ファイルは空として扱い、記帳を止めない" $
        withTempDir $ \root -> do
            createDirectoryIfMissing True (root </> ".owl" </> "state")
            BS.writeFile (root </> ".owl" </> "state" </> "discovery-leases.json") "not json"
            loaded <- loadLeaseAnnouncements root
            loaded `shouldBe` []
            isJust (verify (fromJust (signLeaseAnnouncement holderSeed (leaseFor holder))))
                `shouldBe` True
