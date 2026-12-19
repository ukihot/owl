-- | View：入力欄の並び。入力中の欄にだけカーソルを置く。
module Interface.View.Form
    ( drawForm
    , withPreface
    , belowField
    )
where

import Brick.Focus (FocusRing, focusGetCurrent, withFocusRing)
import Brick.Types (Location (..), Widget)
import Brick.Widgets.Core
    ( Padding (..)
    , hLimit
    , padRight
    , translateLayer
    , txt
    , vBox
    , withAttr
    , (<+>)
    )
import Brick.Widgets.Edit (Editor, renderEditor)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Retro (cursorBlank, cursorMark)
import Interface.Preferences (Theme)
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name (..))
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro (sectionHeading)
import Interface.View.Theme (borderStyleFor, cursorAttr)


-- | 題・（欄の名前・入力欄）の並び・知らせ。操作の案内は最下行（'Interface.View.Notice.drawFooter'）。
drawForm
    :: Theme -> Text -> FocusRing Name -> [(Text, Editor Text Name)] -> Maybe Notice -> Widget Name
drawForm theme title ring fields notice =
    vBox
        ( [sectionHeading (borderStyleFor theme) title, blankLine]
            <> zipWith field [0 ..] fields
            <> [blankLine, drawNotice notice]
        )
    where
        field i (label, editor) =
            hLimit labelWidth (padRight Max (mark <+> txt label))
                <+> hLimit 48 (withFocusRing ring (renderEditor (txt . T.concat)) editor)
            where
                mark
                    | focusGetCurrent ring == Just (FieldName i) =
                        withAttr cursorAttr (txt cursorMark)
                    | otherwise = txt cursorBlank


{- | 入力欄の上に文を置く（復旧コードの確認）。文がなければそのまま。
文を置いた画面では 'belowField' の位置がずれるので、候補を出す画面には使わない。
-}
withPreface :: [Text] -> Widget n -> Widget n
withPreface [] w = w
withPreface ls w = vBox (map txt ls <> [blankLine, w])


-- | 欄の名前の幅。
labelWidth :: Int
labelWidth = 24


{- | @i@ 番目の欄のすぐ下に重ねる部品（候補の一覧。FR-MST-007）。
'drawForm' は題と空行の 2 行の後に欄を 1 行ずつ並べる。
-}
belowField :: Int -> Widget n -> Widget n
belowField i = translateLayer (Location (labelWidth, 3 + i))
