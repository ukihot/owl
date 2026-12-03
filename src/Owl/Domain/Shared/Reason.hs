-- | 理由（設計書 5.4）。空の理由は存在できない。
module Owl.Domain.Shared.Reason
    ( Reason
    , ReasonError (..)
    , mkReason
    , reasonToText
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T


newtype Reason = Reason Text
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReasonError = EmptyReason
    deriving stock (Data, Eq, Generic, Show)


reasonToText :: Reason -> Text
reasonToText (Reason t) = t


mkReason :: Text -> Either ReasonError Reason
mkReason raw
    | T.null t = Left EmptyReason
    | otherwise = Right (Reason t)
    where
        t = T.strip raw
