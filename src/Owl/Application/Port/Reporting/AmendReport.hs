-- | 交付済みの報告版を修正した版の確定（FR-RPT-023〜025）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Reporting.AmendReport
    ( AmendmentRequest (..)
    , AmendReportRequest (..)
    , AmendReportResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)


-- | 修正の種類と根拠。判断は短縮 ID、方針は識別子と版。
data AmendmentRequest
    = -- | 過年度誤謬の修正再表示（誤謬の訂正の判断）
      RestateWith (NonEmpty Text)
    | -- | 会計方針の遡及適用（方針の版と、方針の変更の判断）
      ApplyRetrospectively Text Integer (NonEmpty Text)
    | -- | 表示方法の変更による組替え（理由）
      ReclassifyBecause Text
    deriving stock (Eq, Show)


data AmendReportRequest = AmendReportRequest
    { arReport :: Text
    -- ^ 修正する交付済みの版。
    , arAmendment :: AmendmentRequest
    , arTitle :: Maybe Text
    -- ^ 省略すると元の版の表題。
    , arNotes :: [Text]
    }
    deriving stock (Eq, Show)


newtype AmendReportResponse = AmendReportResponse
    { responseAmendedReport :: Text
    }
    deriving stock (Eq, Show)
