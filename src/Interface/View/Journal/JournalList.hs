-- | View：仕訳の一覧。選んだ行が見える位置まで送る。
module Interface.View.Journal.JournalList
    ( drawJournal
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Core
    ( Padding (..)
    , hBox
    , hLimit
    , padLeft
    , padRight
    , txt
    , vBox
    , viewport
    , visible
    )

import Interface.Preferences (Theme)
import Interface.Presenter.Journal.JournalList (JournalScreen (..), RowView (..))
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name (..))
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro (cursorRow, emptyState, panel, sectionHeading)
import Interface.View.Theme (borderStyleFor)


drawJournal :: Theme -> JournalScreen -> Int -> Maybe Notice -> Widget Name
drawJournal theme screen selected notice =
    vBox
        [ sectionHeading style (screenTitle screen)
        , panel style (screenLabel screen) body
        , drawNotice notice
        , -- 最下行は操作の案内と通信の状態に空けておく
          blankLine
        ]
    where
        style = borderStyleFor theme
        rows = screenRows screen
        body
            | null rows = emptyState (screenEmpty screen)
            | otherwise = viewport JournalList Vertical (vBox (zipWith row [0 ..] rows))
        row i r
            | i == selected = visible (cursorRow True (cells r))
            | otherwise = cursorRow False (cells r)
        cells r = hBox (zipWith cell columns (rowCells r))
        cell (width, alignRight) c
            | alignRight = padRight (Pad 2) (hLimit width (padLeft Max (txt c)))
            | width == 0 = txt c
            | otherwise = hLimit width (padRight Max (txt c))
        -- 日付・短縮 ID・状態・金額（右寄せ）・摘要・取消の関係（幅 0 は可変）
        columns = [(11, False), (13, False), (8, False), (16, True), (28, False), (0, False)]
