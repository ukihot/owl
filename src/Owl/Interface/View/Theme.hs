-- | View の共通部分：表示の属性（色）。
module Owl.Interface.View.Theme
    ( attributes
    , selectedAttr
    , succeededAttr
    , failedAttr
    , helpAttr
    )
where

import Brick.AttrMap (AttrMap, AttrName, attrMap, attrName)
import Brick.Util (fg, on)
import Brick.Widgets.Edit (editAttr, editFocusedAttr)

import Graphics.Vty qualified as Vty


selectedAttr, succeededAttr, failedAttr, helpAttr :: AttrName
selectedAttr = attrName "selected"
succeededAttr = attrName "succeeded"
failedAttr = attrName "failed"
helpAttr = attrName "help"


attributes :: AttrMap
attributes =
    attrMap
        Vty.defAttr
        [ (selectedAttr, Vty.black `on` Vty.cyan)
        , (succeededAttr, fg Vty.green)
        , (failedAttr, fg Vty.red)
        , (helpAttr, fg Vty.brightBlack)
        , (editAttr, Vty.white `on` Vty.brightBlack)
        , (editFocusedAttr, Vty.black `on` Vty.yellow)
        ]
