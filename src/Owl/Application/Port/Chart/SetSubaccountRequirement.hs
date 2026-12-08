-- | 補助科目の指定を必須にするかの設定（FR-MST-003, A9）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.SetSubaccountRequirement
    ( SetSubaccountRequirementRequest (..)
    , SetSubaccountRequirementResponse (..)
    )
where

import Data.Text (Text)


data SetSubaccountRequirementRequest = SetSubaccountRequirementRequest
    { srAccount :: Text
    , srRequired :: Bool
    , srReason :: Text
    }
    deriving stock (Eq, Show)


newtype SetSubaccountRequirementResponse = SetSubaccountRequirementResponse {responseRequirementAccount :: Text}
    deriving stock (Eq, Show)
