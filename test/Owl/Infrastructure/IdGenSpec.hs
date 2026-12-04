-- | UUIDv7 の生成（DEC-006）。バージョン・バリアント・時刻部の保証は生成側の責務。
module Owl.Infrastructure.IdGenSpec (spec) where

import Data.Bits (shiftR, (.&.))
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word16, Word64)
import Test.Hspec
import Test.QuickCheck hiding (variant, (.&.))

import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Id
import Owl.Infrastructure.IdGen


version :: UUID.UUID -> Word64
version u = let (hi, _) = UUID.toWords64 u in (hi `shiftR` 12) .&. 0xf


variant :: UUID.UUID -> Word64
variant u = let (_, lo) = UUID.toWords64 u in lo `shiftR` 62


millis :: UUID.UUID -> Word64
millis u = let (hi, _) = UUID.toWords64 u in hi `shiftR` 16


-- 48 ビットに収まる時刻
newtype Ms = Ms Word64 deriving stock Show


instance Arbitrary Ms where
    arbitrary = Ms . (.&. 0xffffffffffff) <$> arbitrary


spec :: Spec
spec = do
    describe "mkUuidV7（純粋部分）" $ do
        it "property: version nibble is 7" $ property $ \(Ms t) (a :: Word16) b ->
            version (mkUuidV7 t a b) === 7
        it "property: variant bits are 10 (RFC 9562)" $ property $ \(Ms t) (a :: Word16) b ->
            variant (mkUuidV7 t a b) === 2
        it "property: the 48-bit timestamp is stored as is" $ property $ \(Ms t) (a :: Word16) b ->
            millis (mkUuidV7 t a b) === t
        it "all-ones random bits never leak into version or variant" $ do
            version (mkUuidV7 0 maxBound maxBound) `shouldBe` 7
            variant (mkUuidV7 0 maxBound maxBound) `shouldBe` 2
        it "property: later timestamps sort after earlier ones" $ property $ \(Ms t1) (Ms t2) a b c d ->
            t1 < t2 ==> mkUuidV7 t1 a b < mkUuidV7 t2 c d

    describe "generateId（IO）" $ do
        it "generates a v7 UUID with the current time" $ do
            t0 <- nowMs
            Id u <- generateId :: IO (Id 'KJournal)
            after' <- nowMs
            version u `shouldBe` 7
            variant u `shouldBe` 2
            millis u `shouldSatisfy` (\m -> t0 <= m && m <= after')
        it "generates distinct ids on consecutive calls" $ do
            ids <- mapM (const (generateId :: IO (Id 'KJournal))) [1 .. 1000 :: Int]
            length ids `shouldBe` 1000
            Set.size (Set.fromList ids) `shouldBe` 1000

    describe "newIdSupply（IO）" $ do
        it "gives distinct v7 UUIDs with the current time for each number of one transaction" $ do
            t0 <- nowMs
            supply <- newIdSupply
            after' <- nowMs
            let
                ids = map supply [0 .. 1000]
            Set.size (Set.fromList ids) `shouldBe` 1001
            all (\u -> version u == 7 && variant u == 2) ids `shouldBe` True
            all (\u -> t0 <= millis u && millis u <= after') ids `shouldBe` True
        it "gives the same UUID for the same number" $ do
            supply <- newIdSupply
            supply 3 `shouldBe` supply 3
        it "differs in the short display form between numbers" $ do
            supply <- newIdSupply
            Set.size (Set.fromList [displayId (Id (supply n) :: Id 'KJournal) | n <- [0 .. 100]]) `shouldBe` 101
        it "gives different UUIDs on separate supplies" $ do
            a <- newIdSupply
            b <- newIdSupply
            a 1 `shouldNotBe` b 1
    where
        nowMs = (\t -> floor (t * 1000)) <$> getPOSIXTime
