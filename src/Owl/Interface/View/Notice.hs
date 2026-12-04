-- | View の共通部分：操作の結果の知らせと、操作の案内。
module Owl.Interface.View.Notice
    ( drawNotice
    , drawHelp
    , blankLine
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (Padding (..), emptyWidget, padTop, txt, vBox, withAttr)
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


drawHelp :: Text -> Widget Name
drawHelp = withAttr helpAttr . txt


-- | 文字のない 1 行。
blankLine :: Widget n
blankLine = padTop (Pad 1) emptyWidget
