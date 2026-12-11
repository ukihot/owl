-- | 組織の RP ID（6.25.1、DEC-036、FR-ACT-002）。ドメインを要さず、組織ごとに分かれる。
module Infrastructure.PasskeySpec (spec) where

import Hasskey (parseRealmRPId, realmRPId, rpIdText)
import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.Passkey


spec :: Spec
spec = describe "organizationRPId（6.25.1 FR-ACT-002）" $ do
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
