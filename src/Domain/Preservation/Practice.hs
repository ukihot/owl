{- | 課税期間の保存の運用の申告（設計書 6.20.3, FR-ETX-004）：電子取引データの検索要件の扱いと、規則の前提への回答。

「ダウンロードの求めに応じる」ことは、令和 6 年 1 月 1 日以後の電子取引では免除の前提であり、それだけでは免除にならない
（電子帳簿保存法施行規則 4 条 1 項）。そのため単独の方法とせず、各規則の前提（利用者の申告）として評価する。
-}
module Domain.Preservation.Practice
    ( SearchArrangement (..)
    , PracticeDeclaration (..)
    , etxPreservationRule
    , salesLimitRule
    , organizedOutputRule
    , graceMeasureRule
    , scannerImportantRule
    , scannerGeneralRule
    , scannerResolutionRule
    , scannerGradationRule
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.LegalRule (Condition, RuleId, constantRuleId)


data SearchArrangement
    = SearchFunction
    | SalesThresholdExemption
    | OrganizedPaperOutput
    | -- | 規則 4 条 3 項の猶予措置（相当の理由がある場合）
      GraceMeasure
    | OtherException Text
    deriving stock (Data, Eq, Generic, Show)


data PracticeDeclaration = PracticeDeclaration {
    declaredArrangement :: SearchArrangement
    , declaredAnswers :: Map Condition Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 電子取引データの保存の要件（'Flag'）。前提に見読可能装置の備付けなど利用者の申告が必要な条件を持つ。
etxPreservationRule :: RuleId
etxPreservationRule = constantRuleId "etx.preservation"


-- | 基準期間の売上高による検索要件の免除（'Threshold'）。
salesLimitRule :: RuleId
salesLimitRule = constantRuleId "etx.search-exemption.sales-limit"


-- | 整理した書面を提示・提出する方法による検索要件の免除（'Flag'）。
organizedOutputRule :: RuleId
organizedOutputRule = constantRuleId "etx.search-exemption.organized-output"


-- | 猶予措置（'Flag'）。
graceMeasureRule :: RuleId
graceMeasureRule = constantRuleId "etx.grace-measure"


-- | スキャナ保存・重要書類の要件（'Flag'。電子帳簿保存法施行規則 2 条 6 項）。
scannerImportantRule :: RuleId
scannerImportantRule = constantRuleId "scanner.preservation.important"


-- | スキャナ保存・一般書類の要件（'Flag'。同 2 条 7 項）。
scannerGeneralRule :: RuleId
scannerGeneralRule = constantRuleId "scanner.preservation.general"


-- | スキャナの解像度の下限（'MinimumCount'：dpi）。
scannerResolutionRule :: RuleId
scannerResolutionRule = constantRuleId "scanner.minimum-resolution"


-- | スキャナの階調の下限（'MinimumCount'）。
scannerGradationRule :: RuleId
scannerGradationRule = constantRuleId "scanner.minimum-gradation"
