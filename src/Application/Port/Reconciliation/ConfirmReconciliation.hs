-- | 口座照合の確定（FR-REC-006, FR-REC-007）：リクエストとレスポンス（Port）。
module Application.Port.Reconciliation.ConfirmReconciliation
    ( ConfirmReconciliationRequest (..)
    , ConfirmReconciliationResponse (..)
    )
where

import Data.Text (Text)

import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Money (Money)


data ConfirmReconciliationRequest = ConfirmReconciliationRequest
    { cfrReconciliation :: Text
    }
    deriving stock (Eq, Show)


data ConfirmReconciliationResponse = ConfirmReconciliationResponse
    { responseConfirmedReconciliation :: Text
    , responseLedgerBalance :: Money
    , responseStatementBalance :: Maybe Money
    , responseDifference :: Maybe Money
    , responseUnexplained :: Maybe Money
    -- ^ 対応付けと説明で埋まらない差異
    , responseUnmatchedObservations :: [Text]
    , responseUnmatchedLines :: [Text]
    , responseCoverageGaps :: [DateRange]
    -- ^ 明細が網羅していない期間
    }
    deriving stock (Eq, Show)
