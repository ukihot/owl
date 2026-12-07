{- | プレゼンター：画面の遷移を待つ間の処理中の表示（設計書 11.7.1）。

通信の表示とは別の区画に、通信の行とは別の色で出す。待っている間は薄くならない。
-}
module Owl.Interface.Presenter.Activity
    ( ActivityRow (..)
    , presentActivity
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime, diffUTCTime)

import Owl.Interface.Catalog.Activity (Activity, activityText, elapsedText)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Presenter.Network.Pulse (spinner)


data ActivityRow = ActivityRow
    { activityGlyph :: Text
    , activityLine :: Text
    }
    deriving stock (Eq, Show)


-- | 時刻 @now@、スピナーのコマ @frame@ で、@since@ から待っている @activity@ の行。
presentActivity :: Language -> UTCTime -> Int -> (Activity, UTCTime) -> ActivityRow
presentActivity lang now frame (activity, since) =
    ActivityRow (spinner frame) (activityText lang activity <> waited)
    where
        seconds = floor (diffUTCTime now since) :: Int
        waited
            | seconds >= 1 = elapsedText lang seconds
            | otherwise = mempty
