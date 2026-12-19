-- | 証憑の記載事項の確認（FR-EVD-010）：リクエストとレスポンス（Port）。
module Application.Port.Evidence.ConfirmDocumentFields
    ( ConfirmDocumentFieldsRequest (..)
    , ConfirmDocumentFieldsResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | 利用者が確認した記載事項。空白だけの文字列は「記載なし」とする。金額は円（返品の通知書などで負もありうる）。
data ConfirmDocumentFieldsRequest = ConfirmDocumentFieldsRequest {
    cfEvidence :: Text
    , cfTransactionDate :: Maybe Day
    , cfIssueDate :: Maybe Day
    , cfAmount :: Maybe Integer
    , cfCounterpartyName :: Maybe Text
    , cfIssuer :: Maybe Text
    , cfRecipient :: Maybe Text
    , cfRegistrationNumber :: Maybe Text
    , cfContent :: Maybe Text
    , cfTaxBreakdown :: Maybe [(Rational, Integer, Integer)]
    -- ^ 税率・対価の額（円）・消費税額等（円）
    }
    deriving stock (Eq, Show)


newtype ConfirmDocumentFieldsResponse = ConfirmDocumentFieldsResponse {responseConfirmedEvidence :: Text}
    deriving stock (Eq, Show)
