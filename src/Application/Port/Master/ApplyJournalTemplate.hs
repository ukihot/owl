-- | 仕訳辞書の展開（FR-MST-005、MS8）：リクエストとレスポンス（Port）。
module Application.Port.Master.ApplyJournalTemplate
    ( ApplyJournalTemplateRequest (..)
    , ApplyJournalTemplateResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data ApplyJournalTemplateRequest = ApplyJournalTemplateRequest {
    ajtTemplate :: Text
    , ajtDate :: Day
    , ajtDescription :: Maybe Text
    -- ^ 省略すれば辞書の摘要を使う
    , ajtAmounts :: [(Int, Integer)]
    -- ^ 明細番号と金額。空欄の明細はここで埋め、固定した金額も上書きできる
    , ajtReason :: Text
    -- ^ 手入力の下書きとして残す理由
    }
    deriving stock (Eq, Show)


-- | 作った下書きの短縮 ID。確定はしていない（MS8）。
newtype ApplyJournalTemplateResponse = ApplyJournalTemplateResponse {responseTemplateDraftEntry :: Text}
    deriving stock (Eq, Show)
