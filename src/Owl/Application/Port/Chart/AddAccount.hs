-- | 勘定科目の追加（FR-ACC-001, FR-ACC-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Chart.AddAccount
    ( AddAccountRequest (..)
    , AddAccountResponse (..)
    )
where

import Data.Text (Text)


-- | 集計科目（親）の下に科目を追加する。親も科目コードで指定する。
data AddAccountRequest = AddAccountRequest
    { aaCode :: Text
    , aaName :: Text
    , aaParent :: Text
    , aaPostable :: Bool
    , aaContra :: Bool
    , aaOpenItem :: Bool
    , aaReconcilable :: Bool
    }
    deriving stock (Eq, Show)


newtype AddAccountResponse = AddAccountResponse {responseAccountCode :: Text}
    deriving stock (Eq, Show)
