{- | View：画面の右下に重ねる通信の表示（設計書 11.7.1）。

上が古く下が新しい行を右に揃え、最下行に状態を置く。画面の遷移を待つ間は、通信の行と状態の間に
処理中の行を別の色で挟む。下の画面は、表示のない所から透けて見える。
-}
module Owl.Interface.View.Network.Pulse
    ( drawPulse
    )
where

import Brick.AttrMap (AttrName)
import Brick.Types (Context (..), Result (..), Size (..), Widget (..), getContext, render)
import Brick.Widgets.Core
    ( Padding (..)
    , hBox
    , padLeft
    , padRight
    , textWidth
    , translateLayer
    , txt
    , vBox
    , withAttr
    )
import Data.Text (Text)
import Graphics.Vty (imageHeight, imageWidth)

import Brick.Types qualified as Brick

import Owl.Interface.Presenter.Activity (ActivityRow (..))
import Owl.Interface.Presenter.Network.Pulse (PulsePanel (..), PulseRow (..))
import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Theme (activityAttr, pulseAttr)


-- | 右下のレイヤー。最下行から @above@ 行だけ上に置く（操作の案内を隠さない）。
drawPulse :: Int -> Maybe ActivityRow -> PulsePanel -> Widget Name
drawPulse above activity panel = bottomRight above (vBox (map line rows))
    where
        rows =
            map pulse (panelRows panel)
                <> [(activityAttr, activityGlyph a, activityLine a) | Just a <- [activity]]
                <> [pulse (panelStatus panel)]
        pulse r = (pulseAttr (pulseMood r) (pulseFade r), pulseGlyph r, pulseText r)
        width = foldr (max . rowWidth) 0 rows
        line r@(attr, glyph, text) =
            padLeft (Pad (width - rowWidth r)) $
                withAttr attr (hBox [padRight (Pad 1) (txt glyph), txt text])


rowWidth :: (AttrName, Text, Text) -> Int
rowWidth (_, glyph, text) = textWidth glyph + 1 + textWidth text


bottomRight :: Int -> Widget n -> Widget n
bottomRight above w =
    Widget Greedy Greedy $ do
        result <- render w
        c <- getContext
        let
            column = max 0 (availWidth c - imageWidth (image result) - 1)
            row = max 0 (availHeight c - imageHeight (image result) - above)
        render (translateLayer (Brick.Location (column, row)) (Widget Fixed Fixed (pure result)))
