{- | 文言：レトロな部品の装飾記号。言語によらないのでカタログの定数に置く
（プレゼンテーション層に文字列・文字リテラルを書かない、UX-019）。
-}
module Interface.Catalog.Retro
    ( badgeOpen
    , badgeClose
    , cursorMark
    , cursorBlank
    , okMark
    , ngMark
    , emptyMark
    , headingMark
    , tabOpen
    , tabClose
    , chipOpen
    , chipClose
    , spinnerFrames
    , meterFull
    , meterEmpty
    , fillChar
    , spaceText
    , barLevels
    , axisMark
    , bandOpen
    , bandClose
    , fillText
    )
where

import Data.Text (Text)

import Data.Text qualified as T


badgeOpen, badgeClose, cursorMark, cursorBlank, okMark, ngMark, emptyMark :: Text
badgeOpen = "▐"
badgeClose = "▌"
cursorMark = "▸ "
cursorBlank = "  "
okMark = "◆ "
ngMark = "◇ "
emptyMark = "· · ·"


headingMark, tabOpen, tabClose, chipOpen, chipClose, spaceText :: Text
headingMark = "◆ "
tabOpen = "\x3010"
tabClose = "\x3011"
chipOpen = "["
chipClose = "]"
spaceText = " "


-- | 処理中の回転（下から満ちるブロック。レトロなメーター風）。
spinnerFrames :: [Text]
spinnerFrames = map T.singleton "▁▂▃▄▅▆▇█"


-- | 進み具合のメーター（'Brick.Widgets.ProgressBar.customProgressBar' の文字）。
meterFull, meterEmpty, fillChar :: Char
meterFull = '█'
meterEmpty = '░'
fillChar = '─'


-- | 棒グラフ・スパークラインの8段階（低い順）。
barLevels :: [Text]
barLevels = map T.singleton "▁▂▃▄▅▆▇█"


axisMark, bandOpen, bandClose :: Text
fillText :: Text
fillText = "─"
axisMark = "│"
bandOpen = "├"
bandClose = "┤"
