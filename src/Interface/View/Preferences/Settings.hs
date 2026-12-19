-- | View：設定の画面。選んだ行を強調する。
module Interface.View.Preferences.Settings
    ( drawSettings
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (Padding (..), hLimit, padRight, txt, vBox, (<+>))

import Interface.Preferences (Theme)
import Interface.Presenter.Notice (Notice)
import Interface.Presenter.Preferences.Settings (SettingLine (..), SettingsScreen (..))
import Interface.View.Name (Name)
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro (cursorRow, panel)
import Interface.View.Theme (borderStyleFor)


drawSettings :: Theme -> SettingsScreen -> Maybe Notice -> Widget Name
drawSettings theme screen notice =
    vBox
        [ panel (borderStyleFor theme) (settingsTitle screen) (vBox (map line (settingsLines screen)))
        , blankLine
        , drawNotice notice
        ]
    where
        line l =
            cursorRow (lineSelected l) $
                hLimit 24 (padRight Max (txt (lineLabel l))) <+> padRight (Pad 1) (txt (lineValue l))
