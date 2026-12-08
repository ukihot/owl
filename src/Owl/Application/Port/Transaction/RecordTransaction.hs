-- | 単純な取引の一括記録（要件 7.1, UX-018）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Transaction.RecordTransaction
    ( RecordTransactionRequest (..)
    , RecordTransactionResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Domain.Fact (FactKind)
import Owl.Domain.Policy (Treatment)


-- | 単純な取引を一つの操作で記録する。事実・判断・仕訳は別々の記録として作られる。
data RecordTransactionRequest = RecordTransactionRequest
    { rtKind :: FactKind
    , rtDate :: Day
    , rtDescription :: Text
    , rtCounterparty :: Maybe Text
    -- ^ 取引先の名称。同じ名称の有効な取引先があれば参照し、なければ同じ Tx で登録する
    , rtAmount :: Integer
    , rtDebit :: Text
    , rtCredit :: Text
    , rtTreatment :: Treatment
    , rtReason :: Maybe Text
    -- ^ 会計判断の理由。省略時はドメインが既定理由を使えるかを判断する
    , rtRecordReason :: Text
    -- ^ 経済的事実を手入力で記録する理由（FR-EVT-003）
    , rtEvidence :: [Text]
    , rtPost :: Bool
    }
    deriving stock (Eq, Show)


data RecordTransactionResponse = RecordTransactionResponse
    { responseFact :: Text
    , responseDecision :: Text
    , responseEntry :: Text
    , responsePosted :: Bool
    }
    deriving stock (Eq, Show)
