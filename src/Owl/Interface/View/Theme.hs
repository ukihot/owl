{- | View の共通部分：表示の属性（色）。カラーテーマごとに組を決める（設計書 11.7.2）。

属性の名前は構成子から作り、文字列を書かない。
-}
module Owl.Interface.View.Theme
    ( attributes
    , selectedAttr
    , succeededAttr
    , failedAttr
    , helpAttr
    , sectionAttr
    , tabAttr
    , pulseAttr
    , activityAttr
    )
where

import Brick.AttrMap (AttrMap, AttrName, attrMap, attrName)
import Brick.Util (fg, on)
import Brick.Widgets.Edit (editAttr, editFocusedAttr)

import Graphics.Vty qualified as Vty

import Owl.Interface.Preferences (Theme (..))
import Owl.Interface.Presenter.Network.Pulse (Fade (..), Mood (..))


data Style
    = SelectedStyle
    | SucceededStyle
    | FailedStyle
    | HelpStyle
    | PulseStyle
    | ActivityStyle
    | SectionStyle
    | TabStyle
    deriving stock Show


styleAttr :: Style -> AttrName
styleAttr = attrName . show


selectedAttr, succeededAttr, failedAttr, helpAttr, activityAttr, sectionAttr, tabAttr :: AttrName
selectedAttr = styleAttr SelectedStyle
succeededAttr = styleAttr SucceededStyle
failedAttr = styleAttr FailedStyle
helpAttr = styleAttr HelpStyle


-- | 表の中の見出しの行（会計要素など）と、選んでいないタブ。
sectionAttr = styleAttr SectionStyle


tabAttr = styleAttr TabStyle


-- | 処理中の行：通信の行と見分けられるよう、地の色を付ける。
activityAttr = styleAttr ActivityStyle


-- | 通信の表示の行：調子ごとの色を、時間とともに暗い灰色へ落とす。
pulseAttr :: Mood -> Fade -> AttrName
pulseAttr m f = styleAttr PulseStyle <> attrName (show m) <> attrName (show f)


attributes :: Theme -> AttrMap
attributes theme =
    attrMap Vty.defAttr $
        [ (pulseAttr m f, pulse theme m f)
        | m <- [minBound .. maxBound]
        , f <- [minBound .. maxBound]
        ]
            <> base theme


base :: Theme -> [(AttrName, Vty.Attr)]
base = \case
    Monochrome ->
        [ (selectedAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo)
        , (succeededAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (failedAttr, Vty.defAttr `Vty.withStyle` Vty.bold `Vty.withStyle` Vty.underline)
        , (helpAttr, Vty.defAttr `Vty.withStyle` Vty.dim)
        , (sectionAttr, Vty.defAttr `Vty.withStyle` Vty.bold)
        , (tabAttr, Vty.defAttr `Vty.withStyle` Vty.dim)
        , (editAttr, Vty.defAttr `Vty.withStyle` Vty.underline)
        , (editFocusedAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo)
        , (activityAttr, Vty.defAttr `Vty.withStyle` Vty.reverseVideo `Vty.withStyle` Vty.bold)
        ]
    theme ->
        [ (selectedAttr, Vty.black `on` accent)
        , (succeededAttr, fg (bright theme Good))
        , (failedAttr, fg (bright theme Bad))
        , (helpAttr, fg Vty.brightBlack)
        , (sectionAttr, fg accent `Vty.withStyle` Vty.bold)
        , (tabAttr, fg Vty.brightBlack)
        , (editAttr, Vty.white `on` Vty.brightBlack)
        , (editFocusedAttr, Vty.black `on` accent)
        , (activityAttr, (Vty.black `on` accent) `Vty.withStyle` Vty.bold)
        ]
        where
            accent = bright theme Calm


pulse :: Theme -> Mood -> Fade -> Vty.Attr
pulse = \case
    Monochrome -> \_ -> \case
        Fresh -> Vty.defAttr `Vty.withStyle` Vty.bold
        Settled -> Vty.defAttr
        Fading -> Vty.defAttr `Vty.withStyle` Vty.dim
        Faint -> Vty.defAttr `Vty.withStyle` Vty.dim
    theme -> \m -> \case
        Fresh -> fg (bright theme m) `Vty.withStyle` Vty.bold
        Settled -> fg (normal theme m)
        Fading -> fg Vty.brightBlack
        Faint -> fg Vty.brightBlack `Vty.withStyle` Vty.dim


-- | 調子ごとの明るい色と、落ち着いた色。
bright, normal :: Theme -> Mood -> Vty.Color
bright theme = \case
    Good -> if theme == Amber then Vty.brightYellow else Vty.brightGreen
    Bad -> Vty.brightRed
    Calm -> if theme == Amber then Vty.yellow else Vty.brightCyan
normal theme = \case
    Good -> if theme == Amber then Vty.yellow else Vty.green
    Bad -> Vty.red
    Calm -> if theme == Amber then Vty.brightBlack else Vty.cyan
