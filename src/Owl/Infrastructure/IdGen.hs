-- | UUIDv7 の生成（DEC-006, RFC 9562）。時刻部は一意性のためだけに使い、順序の根拠にしない（DR-013）。
module Owl.Infrastructure.IdGen
    ( mkUuidV7
    , generateId
    , newIdSupply
    )
where

import Data.Bits (shiftL, (.&.), (.|.))
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.UUID.Types (UUID)
import Data.Word (Word16, Word64)
import System.Entropy (getEntropy)

import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Id


-- | 48 ビットのミリ秒時刻、12 ビットの乱数 a、62 ビットの乱数 b から組み立てる。
mkUuidV7 :: Word64 -> Word16 -> Word64 -> UUID
mkUuidV7 ms a b = UUID.fromWords64 hi lo
    where
        hi = ((ms .&. 0xffffffffffff) `shiftL` 16) .|. 0x7000 .|. (fromIntegral a .&. 0x0fff)
        lo = (b .&. 0x3fffffffffffffff) .|. 0x8000000000000000


generateId :: IO (Id k)
generateId = Id . ($ 0) <$> newIdSupply


{- | 一つの Tx で使う識別子の供給（'Owl.Application.Command.Env.mkIdSupply' に渡す）。
時刻と乱数を一度だけ取り、番号を乱数部に足して、番号ごとに異なる UUIDv7 を返す。
-}
newIdSupply :: IO (Int -> UUID)
newIdSupply = do
    ms <- (\t -> floor (t * 1000)) <$> getPOSIXTime
    bytes <- getEntropy 10
    let
        word = foldl' (\acc x -> acc `shiftL` 8 .|. fromIntegral x) 0 . BS.unpack
        a = fromIntegral (word (BS.take 2 bytes)) :: Word16
        b = word (BS.drop 2 bytes) :: Word64
    pure (\n -> mkUuidV7 ms a (b + fromIntegral n))
