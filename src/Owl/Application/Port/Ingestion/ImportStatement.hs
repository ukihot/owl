-- | 外部明細の取込（FR-IMP-001〜006）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Ingestion.ImportStatement
    ( ImportStatementRequest (..)
    , ImportStatementResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Port.Resolve.Input (EvidenceFileRequest)
import Owl.Domain.Ingestion (ImportResult, RawRow)


data ImportStatementRequest = ImportStatementRequest
    { isFile :: EvidenceFileRequest
    -- ^ 取込元のファイル。証憑として登録される（同じ内容の登録済み証憑があればそれを使う）
    , isProfile :: Text
    -- ^ @名前@ または @名前\@版@
    , isAccount :: Text
    -- ^ 明細の対象となる口座の科目コード
    , isCoverage :: Maybe (Day, Day)
    -- ^ 明細が網羅する期間。省略すると明細の日付から推定する
    , isHeaders :: [Text]
    , isRows :: [RawRow]
    -- ^ Infrastructure がファイルを読み、区切った行
    }
    deriving stock (Eq, Show)


data ImportStatementResponse = ImportStatementResponse
    { responseImport :: Text
    , responseImportEvidence :: Text
    , responseImportResult :: ImportResult
    -- ^ 行数・新規・重複・要確認・失敗の件数と、失敗した行の内容
    , responseObservations :: [Text]
    -- ^ 取り込んだ観測情報（行の順）
    }
    deriving stock (Eq, Show)
