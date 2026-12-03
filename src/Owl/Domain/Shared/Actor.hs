-- | 判断・記録の主体（設計書 5.4）。
module Owl.Domain.Shared.Actor
    ( Actor (..)
    , ActorError (..)
    , mkUser
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T


data Actor
    = User Text
    | -- | システムの処理（例：取込、減価償却の計算）
      System Text
    | -- | 判断規則とその版（P1）
      Rule Text Int
    deriving stock (Data, Eq, Generic, Ord, Show)


data ActorError = EmptyActorName
    deriving stock (Data, Eq, Generic, Show)


mkUser :: Text -> Either ActorError Actor
mkUser raw
    | T.null name = Left EmptyActorName
    | otherwise = Right (User name)
    where
        name = T.strip raw
