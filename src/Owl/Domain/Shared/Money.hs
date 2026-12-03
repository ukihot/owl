-- | 金額（設計書 5.1）。最小通貨単位の整数で保持し、浮動小数点数を使わない。
module Owl.Domain.Shared.Money
    ( Currency (..)
    , Money (..)
    , Positive
    , toMoney
    , mkPositive
    , MoneyError (..)
    , parseCurrency
    , plus
    , RoundingMethod (..)
    , RoundingResult (..)
    , calculateRounding
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)


data Currency = JPY
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data Money = Money {currency :: !Currency, minor :: !Integer}
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 0 より大きい金額。構成子は公開せず 'mkPositive' でのみ作る。
newtype Positive = Positive Money
    deriving stock (Data, Eq, Generic, Ord, Show)


data MoneyError
    = UnsupportedCurrency Text
    | NonPositiveAmount Money
    | CurrencyMismatch Currency Currency
    deriving stock (Data, Eq, Generic, Show)


data RoundingMethod = Down | Up | HalfUp | HalfEven
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data RoundingResult = RoundingResult {exact :: Rational, rounded :: Integer, method :: RoundingMethod}
    deriving stock (Data, Eq, Generic, Show)


toMoney :: Positive -> Money
toMoney (Positive m) = m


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
calculateRounding :: RoundingMethod -> Rational -> (Integer, RoundingResult)
calculateRounding m x = (r, RoundingResult x r m)
    where
        t = truncate x
        frac = abs (x - fromInteger t)
        away = if x > 0 then t + 1 else t - 1
        r = case m of
            Down -> t
            Up -> if frac == 0 then t else away
            HalfUp -> if frac >= 1 / 2 then away else t
            HalfEven -> round x
