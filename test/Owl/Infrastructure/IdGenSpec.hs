-- | UUIDv7 の生成（DEC-006）。バージョン・バリアント・時刻部の保証は生成側の責務。
module Owl.Infrastructure.IdGenSpec (spec) where

import Data.Bits (shiftR, (.&.))
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.UUID.Types qualified as UUID
import Data.Word (Word16, Word64)
import Owl.Domain.Shared.Id
import Owl.Infrastructure.IdGen
import Test.Hspec
import Test.QuickCheck hiding ((.&.), variant)

version :: UUID.UUID -> Word64
version u = let (hi, _) = UUID.toWords64 u in (hi `shiftR` 12) .&. 0xf

variant :: UUID.UUID -> Word64
variant u = let (_, lo) = UUID.toWords64 u in lo `shiftR` 62

millis :: UUID.UUID -> Word64
millis u = let (hi, _) = UUID.toWords64 u in hi `shiftR` 16

-- 48 ビットに収まる時刻
newtype Ms = Ms Word64 deriving stock (Show)

instance Arbitrary Ms where
  arbitrary = Ms . (.&. 0xffffffffffff) <$> arbitrary

spec :: Spec
spec = do
  describe "buildUuidV7（純粋部分）" $ do
    it "property: version nibble is 7" $ property $ \(Ms t) (a :: Word16) b ->
      version (buildUuidV7 t a b) === 7
    it "property: variant bits are 10 (RFC 9562)" $ property $ \(Ms t) (a :: Word16) b ->
      variant (buildUuidV7 t a b) === 2
    it "property: the 48-bit timestamp is stored as is" $ property $ \(Ms t) (a :: Word16) b ->
      millis (buildUuidV7 t a b) === t
    it "all-ones random bits never leak into version or variant" $ do
      version (buildUuidV7 0 maxBound maxBound) `shouldBe` 7
      variant (buildUuidV7 0 maxBound maxBound) `shouldBe` 2
    it "property: later timestamps sort after earlier ones" $ property $ \(Ms t1) (Ms t2) a b c d ->
      t1 < t2 ==> buildUuidV7 t1 a b < buildUuidV7 t2 c d

  describe "generateId（IO）" $ do
    it "generates a v7 UUID with the current time" $ do
      before <- nowMs
      Id u <- generateId :: IO (Id 'KJournal)
      after' <- nowMs
      version u `shouldBe` 7
      variant u `shouldBe` 2
      millis u `shouldSatisfy` (\m -> before <= m && m <= after')
    it "generates distinct ids on consecutive calls" $ do
      ids <- mapM (const (generateId :: IO (Id 'KJournal))) [1 .. 1000 :: Int]
      length ids `shouldBe` 1000
      length (dedupe ids) `shouldBe` 1000
  where
    nowMs = (\t -> floor (t * 1000)) <$> getPOSIXTime
    dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
