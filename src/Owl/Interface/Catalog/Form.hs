-- | 文言：入力欄の共通部分（読めない欄の知らせと操作の案内）。
module Owl.Interface.Catalog.Form
    ( fieldErrorText
    , formHelpText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Form (FieldProblem (..))


-- | 欄の名前と、読めなかった理由。
fieldErrorText :: Language -> Text -> FieldProblem -> Text
fieldErrorText = \case
    English -> \label -> \case
        Missing -> label <> ": required"
        NotADate -> label <> ": not a date (YYYY-MM-DD)"
        NotAnAmount -> label <> ": not an amount (digits, with or without commas)"
        NotOneOf names -> label <> ": choose one of " <> T.intercalate ", " names
    Japanese -> \label -> \case
        Missing -> label <> "：入力が必要です"
        NotADate -> label <> "：日付として読めません（YYYY-MM-DD）"
        NotAnAmount -> label <> "：金額として読めません（数字。カンマで区切ってもよい）"
        NotOneOf names -> label <> "：次のどれかを入力してください：" <> T.intercalate "、" names


formHelpText :: Language -> Text
formHelpText = \case
    English -> "Tab/Shift+Tab move   Enter save   Esc cancel"
    Japanese -> "Tab/Shift+Tab 移動   Enter 保存   Esc 取消"
