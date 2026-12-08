-- | 補助科目の無効化（FR-MST-003）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.DeactivateSubaccount
    ( DeactivateSubaccountRequest (..)
    , DeactivateSubaccountResponse (..)
    )
where

import Data.Text (Text)


data DeactivateSubaccountRequest = DeactivateSubaccountRequest
    { dsAccount :: Text
    , dsCode :: Text
    , dsReason :: Text
    }
    deriving stock (Eq, Show)


newtype DeactivateSubaccountResponse = DeactivateSubaccountResponse {responseDeactivatedCode :: Text}
    deriving stock (Eq, Show)
