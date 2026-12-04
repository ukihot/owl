{- | View：画面の右下に重ねる通信の表示（設計書 11.7.1）。

上が古く下が新しい行を右に揃え、最下行に状態を置く。下の画面は、表示のない所から透けて見える。
-}
module Owl.Interface.View.Network.Pulse
    ( drawPulse
    )
where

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
import Graphics.Vty (imageHeight, imageWidth)

import Brick.Types qualified as Brick

import Owl.Interface.Presenter.Network.Pulse (PulsePanel (..), PulseRow (..))
import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Theme (pulseAttr)


-- | 右下のレイヤー。最下行から @above@ 行だけ上に置く（操作の案内を隠さない）。
drawPulse :: Int -> PulsePanel -> Widget Name
drawPulse above panel = bottomRight above (vBox (map line rows))
    where
        rows = panelRows panel <> [panelStatus panel]
        width = foldr (max . rowWidth) 0 rows
        rowWidth r = textWidth (pulseGlyph r) + 1 + textWidth (pulseText r)
        line r =
            withAttr (pulseAttr (pulseMood r) (pulseFade r)) $
                padLeft (Pad (width - rowWidth r)) (hBox [padRight (Pad 1) (txt (pulseGlyph r)), txt (pulseText r)])


bottomRight :: Int -> Widget n -> Widget n
bottomRight above w =
    Widget Greedy Greedy $ do
        result <- render w
        c <- getContext
        let
            column = max 0 (availWidth c - imageWidth (image result) - 1)
            row = max 0 (availHeight c - imageHeight (image result) - above)
        render (translateLayer (Brick.Location (column, row)) (Widget Fixed Fixed (pure result)))
