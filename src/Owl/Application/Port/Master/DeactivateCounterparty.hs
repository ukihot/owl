-- | 取引先の無効化（FR-MST-004, AC-096）。削除ではなく、過去の記録からの参照は残る（MS4）。：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.DeactivateCounterparty
    ( DeactivateCounterpartyRequest (..)
    , DeactivateCounterpartyResponse (..)
    )
where

import Data.Text (Text)


data DeactivateCounterpartyRequest = DeactivateCounterpartyRequest
    { dcCounterparty :: Text
    , dcReason :: Text
    }
    deriving stock (Eq, Show)


newtype DeactivateCounterpartyResponse = DeactivateCounterpartyResponse {responseDeactivated :: Text}
    deriving stock (Eq, Show)
