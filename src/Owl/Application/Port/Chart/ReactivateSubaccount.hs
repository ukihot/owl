-- | 補助科目の再有効化（FR-MST-003）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.ReactivateSubaccount
    ( ReactivateSubaccountRequest (..)
    , ReactivateSubaccountResponse (..)
    )
where

import Data.Text (Text)


data ReactivateSubaccountRequest = ReactivateSubaccountRequest
    { rsAccount :: Text
    , rsCode :: Text
    , rsReason :: Text
    }
    deriving stock (Eq, Show)


newtype ReactivateSubaccountResponse = ReactivateSubaccountResponse {responseReactivatedCode :: Text}
    deriving stock (Eq, Show)
