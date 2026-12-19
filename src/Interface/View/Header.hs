-- | View：画面の最上行。左に今いる画面までの道筋（最後が今の画面）、右に owl の版、下に罫線。
module Interface.View.Header
    ( drawHeader
    , belowHeader
    )
where

import Brick.Types (Location (..), Widget)
import Brick.Widgets.Core (Padding (..), hBox, padLeft, translateLayer, txt, vBox, withAttr)
import Data.List (intersperse)
import Data.Text (Text)

import Interface.Preferences (Theme)
import Interface.View.Name (Name)
import Interface.View.Retro (badge, divider)
import Interface.View.Theme (borderStyleFor, helpAttr)


-- | 区切り・道筋（最初が出発点、今の画面は札）・版の札と、テーマの罫線。
drawHeader :: Theme -> Text -> [Text] -> Text -> Widget Name
drawHeader theme separator crumbs version =
    vBox
        [ hBox
            ( intersperse (withAttr helpAttr (txt separator)) (marked crumbs)
                <> [padLeft Max (badge version)]
            )
        , divider (borderStyleFor theme)
        ]
    where
        marked = \case
            [] -> []
            [current] -> [badge current]
            c : cs -> withAttr helpAttr (txt c) : marked cs


-- | 画面の左上を原点とするレイヤーを、最上行の下へずらす。
belowHeader :: Widget n -> Widget n
belowHeader = translateLayer (Location (0, 2))
