-- | 証憑と取引先マスタの関連付けの変更（FR-MST-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Evidence.ChangeEvidenceCounterparty
    ( ChangeEvidenceCounterpartyRequest (..)
    , ChangeEvidenceCounterpartyResponse (..)
    )
where

import Data.Text (Text)


data ChangeEvidenceCounterpartyRequest = ChangeEvidenceCounterpartyRequest
    { ecEvidence :: Text
    , ecCounterparty :: Maybe Text
    -- ^ 取引先の短縮 ID（@CP-@）。関連付けを外すときは 'Nothing'
    , ecReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeEvidenceCounterpartyResponse = ChangeEvidenceCounterpartyResponse {responseEvidenceCounterparty :: Text}
    deriving stock (Eq, Show)
