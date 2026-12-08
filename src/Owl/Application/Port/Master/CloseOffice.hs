-- | 事業所の閉鎖（FR-MST-001, MS1, MS2）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Master.CloseOffice
    ( CloseOfficeRequest (..)
    , CloseOfficeResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data CloseOfficeRequest = CloseOfficeRequest
    { clOffice :: Text
    , clClosedOn :: Day
    , clSuccessor :: Maybe Text
    -- ^ 閉鎖するのが主たる事業所のときの後継。
    , clReason :: Text
    }
    deriving stock (Eq, Show)


newtype CloseOfficeResponse = CloseOfficeResponse {responseClosedOffice :: Text}
    deriving stock (Eq, Show)
