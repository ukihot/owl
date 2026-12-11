{- | Membership Epoch（設計書 6.22・6.25）。組織の構成（端末・利用者・パスキー）の版。

Tx は作った時点の Epoch を持ち、その Tx での権限は Tx の Epoch の構成で判定する。
Tx が構成を変えると、その変更は次の Epoch（'nextEpoch'）から効く。
-}
module Domain.Shared.Epoch
    ( Epoch (..)
    , genesisEpoch
    , nextEpoch
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)


newtype Epoch = Epoch Natural
    deriving stock (Data, Eq, Generic, Ord, Show)


genesisEpoch :: Epoch
genesisEpoch = Epoch 0


nextEpoch :: Epoch -> Epoch
nextEpoch (Epoch n) = Epoch (n + 1)
