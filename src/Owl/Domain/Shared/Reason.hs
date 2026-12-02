-- | 理由（設計書 5.4）。空の理由は存在できない。
module Owl.Domain.Shared.Reason
  ( Reason
  , ReasonError (..)
  , mkReason
  , reasonText
  ) where

import Data.Text (Text)
import Data.Text qualified as T

newtype Reason = Reason Text
  deriving stock (Eq, Ord, Show)

data ReasonError = EmptyReason
  deriving stock (Eq, Show)

reasonText :: Reason -> Text
reasonText (Reason t) = t

mkReason :: Text -> Either ReasonError Reason
mkReason raw
  | T.null t = Left EmptyReason
  | otherwise = Right (Reason t)
  where
    t = T.strip raw
