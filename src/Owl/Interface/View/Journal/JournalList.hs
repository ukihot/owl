-- | View：仕訳の一覧。選んだ行が見える位置まで送る。
module Owl.Interface.View.Journal.JournalList
    ( drawJournal
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Border (borderWithLabel)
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
    , withAttr
    , (<+>)
    )
import Data.Text (Text)

import Owl.Interface.Presenter.Journal.JournalList (RowView (..))
import Owl.Interface.Presenter.Notice (Notice)
import Owl.Interface.View.Name (Name (..))
import Owl.Interface.View.Notice (drawHelp, drawNotice)
import Owl.Interface.View.Theme (selectedAttr)


drawJournal :: Text -> [RowView] -> Int -> Maybe Notice -> Widget Name
drawJournal title rows selected notice =
    vBox
        [ txt title
        , borderWithLabel (txt " Journal ") body
        , drawNotice notice
        , drawHelp "↑/↓ select   n new transaction   r reverse selected   q quit"
        ]
    where
        body
            | null rows =
                txt "No journal entries yet. Press n to record a transaction." <+> padRight Max (txt " ")
            | otherwise = viewport JournalList Vertical (vBox (zipWith row [0 ..] rows))
        row i r
            | i == selected = visible (withAttr selectedAttr (cells r))
            | otherwise = cells r
        cells r = hBox (zipWith cell columns (rowCells r))
        cell (width, alignRight) c
            | alignRight = hLimit width (padLeft Max (txt c)) <+> txt "  "
            | width == 0 = txt c
            | otherwise = hLimit width (padRight Max (txt c))
        -- 日付・短縮 ID・状態・金額（右寄せ）・摘要・取消の関係（幅 0 は可変）
        columns = [(11, False), (13, False), (8, False), (16, True), (28, False), (0, False)]
