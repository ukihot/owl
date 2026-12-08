-- | 補助科目の追加（FR-MST-003, A8）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.AddSubaccount
    ( AddSubaccountRequest (..)
    , AddSubaccountResponse (..)
    )
where

import Data.Text (Text)


data AddSubaccountRequest = AddSubaccountRequest
    { asAccount :: Text
    -- ^ 親の勘定科目のコード
    , asCode :: Text
    , asName :: Text
    }
    deriving stock (Eq, Show)


newtype AddSubaccountResponse = AddSubaccountResponse {responseSubaccountCode :: Text}
    deriving stock (Eq, Show)
