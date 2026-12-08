-- | 補助科目のコード・名称の変更（FR-MST-003, A8）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.ChangeSubaccount
    ( ChangeSubaccountRequest (..)
    , ChangeSubaccountResponse (..)
    )
where

import Data.Text (Text)


data ChangeSubaccountRequest = ChangeSubaccountRequest
    { csAccount :: Text
    , csCode :: Text
    , csNewCode :: Text
    , csNewName :: Text
    , csReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeSubaccountResponse = ChangeSubaccountResponse {responseChangedCode :: Text}
    deriving stock (Eq, Show)
