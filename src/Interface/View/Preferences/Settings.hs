-- | View：設定の画面。選んだ行を強調する。
module Interface.View.Preferences.Settings
    ( drawSettings
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (Padding (..), hLimit, padRight, txt, vBox, withAttr, (<+>))

import Interface.Presenter.Notice (Notice)
import Interface.Presenter.Preferences.Settings (SettingLine (..), SettingsScreen (..))
import Interface.View.Name (Name)
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Theme (selectedAttr)


drawSettings :: SettingsScreen -> Maybe Notice -> Widget Name
drawSettings screen notice =
    vBox
        ( [txt (settingsTitle screen), blankLine]
            <> map line (settingsLines screen)
            <> [blankLine, drawNotice notice]
        )
    where
        line l =
            (if lineSelected l then withAttr selectedAttr else id) $
                hLimit 24 (padRight Max (txt (lineLabel l))) <+> padRight (Pad 1) (txt (lineValue l))
