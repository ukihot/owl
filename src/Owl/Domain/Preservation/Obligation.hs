{- | 保存義務（設計書 6.20.1, FR-PRS-002, FR-RET-*）。集約ルート。

保存義務は証憑ごとに持ち、保存期間の計算の履歴を持つ。再計算は新しい記録で前の記録を残す（FR-RET-005）。
訂正・取下げ・Waiver では終わらず、解除は評価し直して期限を過ぎた場合だけ（6.20.6・6.20.7）。
構成子は公開しない。
-}
module Owl.Domain.Preservation.Obligation
    ( ObligationId
    , ObligationInput (..)
    , RetentionRecord (..)
    , ObligationStatus (..)
    , PreservationObligation
    , obligationId
    , obligationEvidence
    , obligationPeriod
    , obligationInput
    , obligationRetention
    , obligationStatus
    , isActiveObligation
    , latestRetention
    , establishObligation
    , retentionInputFor
    , calculateWith
    , addRetention
    , releaseObligation
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NonEmpty

import Owl.Domain.LegalRule (LegalRuleRef, RuleSet, RuleSetVersion)
import Owl.Domain.Preservation.Retention
import Owl.Domain.Shared.DateRange (DateRange)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Taxpayer (ConsumptionTaxStatus (..), PeriodProfile (..), TaxPeriodId)


type ObligationId = Id 'KObligation


-- | 保存義務ごとに利用者が与える値。納税者の属性は課税期間の記録から取る。
data ObligationInput = ObligationInput
    { obligationCategory :: DocumentCategory
    , obligationBaseDay :: Maybe Day
    , obligationDeductionClaimed :: Maybe Bool
    , obligationLossYear :: Maybe Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 保存期間の計算の記録（入力・規則の組の版・結果・再計算の理由）。
data RetentionRecord = RetentionRecord
    { recordedInput :: RetentionInput
    , recordedRuleSet :: RuleSetVersion
    , recordedResult :: RetentionResult
    , recordedReason :: Maybe Reason
    }
    deriving stock (Data, Eq, Generic, Show)


data ObligationStatus = ActiveObligation | Released Reason [LegalRuleRef]
    deriving stock (Data, Eq, Generic, Show)


data PreservationObligation = PreservationObligation
    { storedObligationId :: ObligationId
    , storedEvidence :: Id 'KEvidence
    , storedPeriod :: TaxPeriodId
    , storedInput :: ObligationInput
    , storedRetention :: NonEmpty RetentionRecord
    -- ^ 新しい記録が先頭
    , storedStatus :: ObligationStatus
    }
    deriving stock (Data, Eq, Generic, Show)


obligationId :: PreservationObligation -> ObligationId
obligationId = storedObligationId


obligationEvidence :: PreservationObligation -> Id 'KEvidence
obligationEvidence = storedEvidence


obligationPeriod :: PreservationObligation -> TaxPeriodId
obligationPeriod = storedPeriod


obligationInput :: PreservationObligation -> ObligationInput
obligationInput = storedInput


-- | 保存期間の計算の履歴（新しい記録が先頭）。
obligationRetention :: PreservationObligation -> NonEmpty RetentionRecord
obligationRetention = storedRetention


obligationStatus :: PreservationObligation -> ObligationStatus
obligationStatus = storedStatus


isActiveObligation :: PreservationObligation -> Bool
isActiveObligation = (== ActiveObligation) . storedStatus


latestRetention :: PreservationObligation -> RetentionRecord
latestRetention = NonEmpty.head . storedRetention


establishObligation
    :: ObligationId
    -> Id 'KEvidence
    -> TaxPeriodId
    -> ObligationInput
    -> RetentionRecord
    -> PreservationObligation
establishObligation i e p input record = PreservationObligation i e p input (record :| []) ActiveObligation


-- | 課税期間の属性と事業年度から、保存期間の計算の入力を作る（登録日は使わない）。
retentionInputFor :: PeriodProfile -> DateRange -> ObligationInput -> RetentionInput
retentionInputFor profile year input =
    RetentionInput
        { retentionTaxpayer = profileTaxpayerType profile
        , retentionFiling = profileFiling profile
        , retentionCategory = obligationCategory input
        , retentionBaseDay = obligationBaseDay input
        , retentionBusinessYear = year
        , retentionConsumptionTaxPeriod = case profileConsumptionTax profile of
            TaxableBusiness -> Just (profileRange profile)
            ExemptBusiness -> Nothing
        , retentionDeductionClaimed = obligationDeductionClaimed input
        , retentionLossYear = obligationLossYear input
        , retentionFilingExtension = profileFilingExtension profile
        }


-- | 規則の組で計算した記録。
calculateWith :: RuleSet -> RuleSetVersion -> RetentionInput -> Maybe Reason -> RetentionRecord
calculateWith set version input = RetentionRecord input version (calculateRetention set input)


addRetention :: RetentionRecord -> PreservationObligation -> PreservationObligation
addRetention record o = o {storedRetention = NonEmpty.cons record (storedRetention o)}


releaseObligation :: Reason -> [LegalRuleRef] -> PreservationObligation -> PreservationObligation
releaseObligation r refs o = o {storedStatus = Released r refs}
