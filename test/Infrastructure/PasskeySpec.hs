-- | 組織の RP ID と証拠の検証（6.25.1・6.25.4、DEC-036、FR-ACT-002）。
module Infrastructure.PasskeySpec (spec) where

import Data.Maybe (isJust)
import Hasskey (parseRealmRPId, realmRPId, rpIdText)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Actor.Registry (ActorId, OrganizationId, PasskeyEvidence (..))
import Domain.Shared.Digest (sha256)
import Infrastructure.Passkey
import Support.Fixtures (mkId)
import Support.PasskeyFixture
    ( makeEvidence
    , testCredentialId
    , testPublicKey
    )


spec :: Spec
spec = do
    rpIdSpec
    evidenceSpec


rpIdSpec :: Spec
rpIdSpec = describe "organizationRPId（6.25.1 FR-ACT-002）" $ do
    it "owl.<小文字の組織 ID>.hasskey.invalid になる" $
        fmap rpIdText (organizationRPId organization)
            `shouldBe` Right "owl.0193f1c2-7a4e-7c11-9d2a-3f9a2c7171e1.hasskey.invalid"
    it "hasskey の realm として読み戻せ、同じ RP ID になる" $
        case organizationRPId organization of
            Left failure -> expectationFailure (show failure)
            Right rpId -> fmap realmRPId (parseRealmRPId (rpIdText rpId)) `shouldBe` Right rpId
    it "組織が違えば RP ID も違う（別の組織のパスキーで承認できない）" $
        property $ \(a, b) ->
            let
                ua = UUID.fromWords64 a 0x8000000000000000
                ub = UUID.fromWords64 b 0x8000000000000000
            in
                ua /= ub ==> organizationRPId ua /= organizationRPId ub
    it "どの組織 ID でも RP ID を作れる" $
        property $ \(hi, lo) ->
            either
                (const False)
                (T.isSuffixOf ".hasskey.invalid" . rpIdText)
                (organizationRPId (UUID.fromWords64 hi lo))
    where
        organization = UUID.fromWords64 0x0193f1c27a4e7c11 0x9d2a3f9a2c7171e1


-- 証拠の検証（6.25.4） ---------------------------------------------------------

testOrg :: OrganizationId
testOrg = mkId 100


testActor :: ActorId
testActor = mkId 10


evidenceSpec :: Spec
evidenceSpec = describe "証拠の検証（6.25.4 T12-04）" $ do
    it "正しい証拠は事実になる" $ do
        let
            digest = sha256 "tx-content"
        evidence <- makeEvidence testOrg digest True
        verifyEvidenceAssertion testOrg digest testActor testCredentialId testPublicKey evidence
            `shouldSatisfy` isJust

    it "別のチャレンジ・別の組織・UV なしの証拠は拒否する" $ do
        let
            digest = sha256 "tx-content"
        evidence <- makeEvidence testOrg digest True
        verifyEvidenceAssertion testOrg (sha256 "other") testActor testCredentialId testPublicKey evidence
            `shouldBe` Nothing
        verifyEvidenceAssertion (mkId 101) digest testActor testCredentialId testPublicKey evidence
            `shouldBe` Nothing
        unverified <- makeEvidence testOrg digest False
        verifyEvidenceAssertion testOrg digest testActor testCredentialId testPublicKey unverified
            `shouldBe` Nothing

    it "改変した署名・client data は拒否する" $ do
        let
            digest = sha256 "tx-content"
        evidence <- makeEvidence testOrg digest True
        verifyEvidenceAssertion
            testOrg
            digest
            testActor
            testCredentialId
            testPublicKey
            evidence {evidenceSignature = BS.map (+ 1) (evidenceSignature evidence)}
            `shouldBe` Nothing
        verifyEvidenceAssertion
            testOrg
            digest
            testActor
            testCredentialId
            testPublicKey
            evidence {evidenceClientData = "{}"}
            `shouldBe` Nothing
