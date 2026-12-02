-- | 口座照合の開始（FR-REC-001, FR-REC-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Reconciliation.StartReconciliation
    ( StatementBalanceRequest (..)
    , StartReconciliationRequest (..)
    , StartReconciliationResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | 明細に記載された残高（手入力）。根拠の証憑を必須とする。
data StatementBalanceRequest = StatementBalanceRequest
    { sbDate :: Day
    , sbAmount :: Integer
    , sbEvidence :: Text
    }
    deriving stock (Eq, Show)


data StartReconciliationRequest = StartReconciliationRequest
    { stAccount :: Text
    , stImports :: [Text]
    -- ^ 照合に使う明細の取込
    , stCoverage :: (Day, Day)
    , stBalance :: Maybe StatementBalanceRequest
    , stReplaces :: Maybe Text
    -- ^ 置き換える確定済みの照合
    }
    deriving stock (Eq, Show)


newtype StartReconciliationResponse = StartReconciliationResponse {responseReconciliation :: Text}
    deriving stock (Eq, Show)
