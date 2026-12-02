-- | 仕訳の取消（FR-COR-001, J10）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Journal.ReverseJournal
    ( ReverseJournalRequest (..)
    , ReverseJournalResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | 仕訳の取消。消込も一緒に取り消すのは、利用者が明示したとき（@rvCancelClearings@）だけ（J10）。
data ReverseJournalRequest = ReverseJournalRequest
    { rvEntry :: Text
    , rvDate :: Day
    , rvReason :: Text
    , rvCancelClearings :: Bool
    }
    deriving stock (Eq, Show)


-- | 取消の結果。一緒に取り消した消込も示す（何が起きたかを利用者が確認できる）。
data ReverseJournalResponse = ReverseJournalResponse
    { responseReversal :: Text
    , responseCancelledClearings :: [Text]
    }
    deriving stock (Eq, Show)
