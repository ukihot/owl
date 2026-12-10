-- | View：画面の最上行。左に今いる画面までの道筋（最後が今の画面）、右に owl の版、下に罫線。
module Owl.Interface.View.Header
    ( drawHeader
    , belowHeader
    )
where

import Brick.Types (Location (..), Widget)
import Brick.Widgets.Border (hBorder)
import Brick.Widgets.Core (Padding (..), hBox, padLeft, translateLayer, txt, vBox, withAttr)
import Data.List (intersperse)
import Data.Text (Text)

import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Theme (helpAttr, selectedAttr)


-- | 区切り・道筋（最初が出発点）・版の表示。
drawHeader :: Text -> [Text] -> Text -> Widget Name
drawHeader separator crumbs version =
    vBox
        [ hBox
            ( intersperse (withAttr helpAttr (txt separator)) (marked crumbs)
                <> [padLeft Max (withAttr helpAttr (txt version))]
            )
        , hBorder
        ]
    where
        marked = \case
            [] -> []
            [current] -> [withAttr selectedAttr (txt current)]
            c : cs -> withAttr helpAttr (txt c) : marked cs


-- | 画面の左上を原点とするレイヤーを、最上行の下へずらす。
belowHeader :: Widget n -> Widget n
belowHeader = translateLayer (Location (0, 2))
