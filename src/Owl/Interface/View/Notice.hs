-- | View の共通部分：操作の結果の知らせと、操作の案内。
module Owl.Interface.View.Notice
    ( drawNotice
    , drawHelp
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (txt, vBox, withAttr)
import Data.Text (Text)

import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Theme (failedAttr, helpAttr, succeededAttr)


drawNotice :: Maybe Notice -> Widget Name
drawNotice = \case
    Nothing -> txt " "
    Just (Notice tone ls) -> withAttr (toneAttr tone) (vBox (map txt (if null ls then [" "] else ls)))
    where
        toneAttr = \case
            Succeeded -> succeededAttr
            Failed -> failedAttr


drawHelp :: Text -> Widget Name
drawHelp = withAttr helpAttr . txt
