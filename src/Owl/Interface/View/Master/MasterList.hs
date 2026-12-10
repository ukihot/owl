{- | View：マスタ画面（設計書 11.7）。上にタブ、中に表（'Brick.Widgets.Table'）、下に知らせと操作の案内。
会計要素などの見出しの行は表の 1 行として太字で示し、選んだ行が見える位置まで送る。
-}
module Owl.Interface.View.Master.MasterList
    ( drawMaster
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Border (borderWithLabel)
import Brick.Widgets.Core
    ( Padding (..)
    , emptyWidget
    , hBox
    , padLeftRight
    , padRight
    , txt
    , vBox
    , viewport
    , visible
    , withAttr
    , (<+>)
    )
import Brick.Widgets.Table (renderTable, rowBorders, surroundingBorder, table)

import Owl.Interface.Presenter.Master.MasterList (MasterRow (..), MasterScreen (..))
import Owl.Interface.Presenter.Notice (Notice)
import Owl.Interface.View.Name (Name (..))
import Owl.Interface.View.Notice (blankLine, drawNotice)
import Owl.Interface.View.Theme (sectionAttr, selectedAttr, tabAttr)


-- | @selected@ は見出しの行も数えた、表の行の位置。
drawMaster :: MasterScreen -> Int -> Maybe Notice -> Widget Name
drawMaster screen selected notice =
    vBox
        [ hBox (map tab (masterTabs screen))
        , borderWithLabel (txt (masterTitle screen)) body
        , drawNotice notice
        , -- 最下行は操作の案内と通信の状態に空けておく
          blankLine
        ]
    where
        tab (name, chosen) = withAttr (if chosen then selectedAttr else tabAttr) (padLeftRight 1 (txt name))
        body = case masterEmpty screen of
            Just empty -> txt empty <+> padRight Max emptyWidget
            Nothing ->
                viewport MasterList Vertical $
                    renderTable
                        ( surroundingBorder False . rowBorders False $
                            table (map heading (masterHeader screen) : zipWith row [0 ..] (masterRows screen))
                        )
        columns = length (masterHeader screen)
        heading = withAttr sectionAttr . padRight (Pad 2) . txt
        cell = padRight (Pad 2) . txt
        row i r
            | i == selected = case map (withAttr selectedAttr) (cellsOf r) of
                first : rest -> visible first : rest
                [] -> []
            | otherwise = cellsOf r
        -- 表の行はどれも列の数をそろえる（見出しの行は残りの列を空にする）
        cellsOf = \case
            SectionRow title -> take columns (heading title : repeat (txt mempty))
            ItemRow _ cells -> take columns (map cell cells <> repeat (txt mempty))
