-- | View の共通部分：操作の結果の知らせと、最下行の操作の案内。
module Owl.Interface.View.Notice
    ( drawNotice
    , drawFooter
    , blankLine
    )
where

import Brick.Types (Location (..), Size (..), Widget (..), availHeight, getContext, render)
import Brick.Widgets.Core (Padding (..), emptyWidget, padTop, translateLayer, txt, vBox, withAttr)
import Data.Text (Text)

import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Theme (failedAttr, helpAttr, succeededAttr)


drawNotice :: Maybe Notice -> Widget Name
drawNotice = \case
    Just (Notice tone ls@(_ : _)) -> withAttr (toneAttr tone) (vBox (map txt ls))
    _ -> blankLine
    where
        toneAttr = \case
            Succeeded -> succeededAttr
            Failed -> failedAttr


-- | 操作の案内を、画面の最下行の左端に置くレイヤー（右下の通信の状態と同じ行）。
drawFooter :: Text -> Widget Name
drawFooter help =
    Widget Greedy Greedy $ do
        c <- getContext
        line <- render (withAttr helpAttr (txt help))
        render (translateLayer (Location (0, max 0 (availHeight c - 1))) (Widget Fixed Fixed (pure line)))


-- | 文字のない 1 行。
blankLine :: Widget n
blankLine = padTop (Pad 1) emptyWidget
