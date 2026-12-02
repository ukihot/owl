-- | 金額（設計書 5.1）。最小通貨単位の整数で保持し、浮動小数点数を使わない。
module Owl.Domain.Shared.Money
  ( Currency (..)
  , Money (..)
  , Positive
  , getPositive
  , mkPositive
  , MoneyError (..)
  , parseCurrency
  , plus
  , RoundingMode (..)
  , RoundingTrace (..)
  , roundMinor
  ) where

import Data.Text (Text)

data Currency = JPY
  deriving stock (Eq, Ord, Show, Bounded, Enum)

data Money = Money {currency :: !Currency, minor :: !Integer}
  deriving stock (Eq, Ord, Show)

-- | 0 より大きい金額。構成子は公開せず 'mkPositive' でのみ作る。
newtype Positive = Positive Money
  deriving stock (Eq, Ord, Show)

data MoneyError
  = UnsupportedCurrency Text
  | NonPositiveAmount Money
  | CurrencyMismatch Currency Currency
  deriving stock (Eq, Show)

data RoundingMode = Down | Up | HalfUp | HalfEven
  deriving stock (Eq, Show, Bounded, Enum)

data RoundingTrace = RoundingTrace {exact :: Rational, rounded :: Integer, mode :: RoundingMode}
  deriving stock (Eq, Show)

getPositive :: Positive -> Money
getPositive (Positive m) = m

-- | ISO 4217 の大文字コードのみ受け付ける（DR-003）。
parseCurrency :: Text -> Either MoneyError Currency
parseCurrency "JPY" = Right JPY
parseCurrency t = Left (UnsupportedCurrency t)

mkPositive :: Money -> Either MoneyError Positive
mkPositive m
  | minor m > 0 = Right (Positive m)
  | otherwise = Left (NonPositiveAmount m)

plus :: Money -> Money -> Either MoneyError Money
plus (Money c a) (Money d b)
  | c /= d = Left (CurrencyMismatch c d)
  | otherwise = Right (Money c (a + b))

-- | 一度だけ丸め、丸め前の値と方式を記録する（DR-004, FR-TRC-014）。
roundMinor :: RoundingMode -> Rational -> (Integer, RoundingTrace)
roundMinor m x = (r, RoundingTrace x r m)
  where
    t = truncate x
    frac = abs (x - fromInteger t)
    away = if x > 0 then t + 1 else t - 1
    r = case m of
      Down -> t
      Up -> if frac == 0 then t else away
      HalfUp -> if frac >= 1 / 2 then away else t
      HalfEven -> round x
