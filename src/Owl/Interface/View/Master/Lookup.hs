{- | View：入力欄の候補とマスタの参照（FR-MST-007）。
候補は入力欄のすぐ下に重ね、マスタは入力欄の画面の中央にモーダルとして重ねる（どちらも画面は移らない）。
-}
module Owl.Interface.View.Master.Lookup
    ( drawSuggestions
    , drawLookup
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Border (border, borderWithLabel)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Core
    ( Padding (..)
    , hLimitPercent
    , padRight
    , txt
    , vBox
    , vLimitPercent
    , viewport
    , visible
    , withAttr
    )
import Brick.Widgets.Table (columnBorders, renderTable, rowBorders, surroundingBorder, table)
import Data.Text (Text)

import Owl.Interface.Presenter.Master.Lookup (LookupItem (..), LookupScreen (..))
import Owl.Interface.View.Name (Name (..))
import Owl.Interface.View.Notice (drawHelp)
import Owl.Interface.View.Theme (sectionAttr, selectedAttr)


-- | 欄の下の候補。@selected@ は選んでいる候補（候補に移る前は 'Nothing'）。
drawSuggestions :: [LookupItem] -> Maybe Int -> Widget Name
drawSuggestions items selected = border (grid (zipWith (row selected) [0 ..] items))


-- | マスタの全部の項目（@selected@ は選んでいる項目）。
drawLookup :: LookupScreen -> Int -> Widget Name
drawLookup screen selected =
    centerLayer . borderWithLabel (txt (lookupTitleText screen)) . hLimitPercent 80 . vLimitPercent 70 $
        vBox [body, drawHelp (lookupHelp screen)]
    where
        items = lookupItems screen
        body
            | null items = txt (lookupEmpty screen)
            | otherwise =
                viewport LookupList Vertical $
                    grid
                        (map (withAttr sectionAttr . cell) (lookupHeader screen) : zipWith (row (Just selected)) [0 ..] items)


row :: Maybe Int -> Int -> LookupItem -> [Widget Name]
row selected i item
    | Just i == selected = case map (withAttr selectedAttr . cell) (itemCells item) of
        first : rest -> visible first : rest
        [] -> []
    | otherwise = map cell (itemCells item)


cell :: Text -> Widget Name
cell = padRight (Pad 2) . txt


-- | 罫線のない表（列をそろえる）。
grid :: [[Widget Name]] -> Widget Name
grid = renderTable . surroundingBorder False . rowBorders False . columnBorders False . table
