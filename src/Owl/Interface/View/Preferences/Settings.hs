-- | View：設定の画面。選んだ行を強調する。
module Owl.Interface.View.Preferences.Settings
    ( drawSettings
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (Padding (..), hLimit, padRight, txt, vBox, withAttr, (<+>))

import Owl.Interface.Presenter.Notice (Notice)
import Owl.Interface.Presenter.Preferences.Settings (SettingLine (..), SettingsScreen (..))
import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Notice (blankLine, drawHelp, drawNotice)
import Owl.Interface.View.Theme (selectedAttr)


drawSettings :: SettingsScreen -> Maybe Notice -> Widget Name
drawSettings screen notice =
    vBox
        ( [txt (settingsTitle screen), blankLine]
            <> map line (settingsLines screen)
            <> [blankLine, drawNotice notice, drawHelp (settingsHelp screen)]
        )
    where
        line l =
            (if lineSelected l then withAttr selectedAttr else id) $
                hLimit 24 (padRight Max (txt (lineLabel l))) <+> padRight (Pad 1) (txt (lineValue l))
