{- | View：入力欄の候補とマスタの参照（FR-MST-007）。
候補は入力欄のすぐ下に重ね、マスタは入力欄の画面の中央にモーダルとして重ねる（どちらも画面は移らない）。
-}
module Interface.View.Master.Lookup
    ( drawSuggestions
    , drawLookup
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Border (border)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Core
    ( Padding (..)
    , hLimitPercent
    , padRight
    , txt
    , vLimitPercent
    , viewport
    , visible
    , withAttr
    , withBorderStyle
    )
import Brick.Widgets.Table (columnBorders, renderTable, rowBorders, surroundingBorder, table)
import Data.Text (Text)

import Interface.Preferences (Theme)
import Interface.Presenter.Master.Lookup (LookupItem (..), LookupScreen (..))
import Interface.View.Name (Name (..))
import Interface.View.Retro (emptyState, panel)
import Interface.View.Theme (borderStyleFor, panelAttr, sectionAttr, selectedAttr)


-- | 欄の下の候補。@selected@ は選んでいる候補（候補に移る前は 'Nothing'）。
drawSuggestions :: Theme -> [LookupItem] -> Maybe Int -> Widget Name
drawSuggestions theme items selected =
    withAttr panelAttr $
        withBorderStyle (borderStyleFor theme) (border (grid (zipWith (row selected) [0 ..] items)))


-- | マスタの全部の項目（@selected@ は選んでいる項目）。
drawLookup :: Theme -> LookupScreen -> Int -> Widget Name
drawLookup theme screen selected =
    centerLayer
        . panel (borderStyleFor theme) (lookupTitleText screen)
        . hLimitPercent 80
        . vLimitPercent 70
        $ body
    where
        items = lookupItems screen
        body
            | null items = emptyState (lookupEmpty screen)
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
