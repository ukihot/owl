{- | コントローラー：新しい帳簿の復旧コードの確認（9.8.5）。示した 24 語のうち 6 番目と 19 番目を打ち直してもらい、
書き留めたことを確かめる。確かめるまで鍵を作らない。
-}
module Owl.Interface.Controller.Book.Recovery
    ( RecoveryField (..)
    , recoveryFields
    , recoveryConfirmed
    )
where

import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Owl.Infrastructure.OpenBook (RecoveryCode, confirmWord)
import Owl.Interface.Controller.Form (Form)


data RecoveryField = SixthWord | NineteenthWord
    deriving stock (Bounded, Enum, Eq, Ord, Show)


recoveryFields :: [(RecoveryField, Text)]
recoveryFields = [(f, mempty) | f <- [minBound .. maxBound]]


-- | 打ち直した 2 語が、示した復旧コードの 6 番目と 19 番目に一致するか（前後の空白は除く）。
recoveryConfirmed :: RecoveryCode -> Form RecoveryField -> Bool
recoveryConfirmed code form = matches SixthWord 5 && matches NineteenthWord 18
    where
        matches field index =
            confirmWord index (TE.encodeUtf8 (T.strip (Map.findWithDefault mempty field form))) code
