-- | View：入力欄の並び。入力中の欄にだけカーソルを置く。
module Owl.Interface.View.Form
    ( drawForm
    )
where

import Brick.Focus (FocusRing, withFocusRing)
import Brick.Types (Widget)
import Brick.Widgets.Core (Padding (..), hLimit, padRight, txt, vBox, (<+>))
import Brick.Widgets.Edit (Editor, renderEditor)
import Data.Text (Text)

import Data.Text qualified as T

import Owl.Interface.Presenter.Notice (Notice)
import Owl.Interface.View.Name (Name)
import Owl.Interface.View.Notice (blankLine, drawHelp, drawNotice)


-- | 題・操作の案内・（欄の名前・入力欄）の並び・知らせ。
drawForm
    :: Text -> Text -> FocusRing Name -> [(Text, Editor Text Name)] -> Maybe Notice -> Widget Name
drawForm title help ring fields notice =
    vBox
        ( [txt title, blankLine]
            <> map field fields
            <> [blankLine, drawNotice notice, drawHelp help]
        )
    where
        field (label, editor) =
            hLimit 24 (padRight Max (txt label))
                <+> hLimit 48 (withFocusRing ring (renderEditor (txt . T.concat)) editor)
