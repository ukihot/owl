{- | 税務（設計書 6.16 の P0 部分、FR-TAX-001〜004, 008, 014）。

税務は財務会計から分けたコンテキストで、事実・仕訳・証憑・納税者を読むだけで、仕訳を生成しない（FR-TAX-001, FR-TAX-006）。
判定は、当時の課税期間の属性と、その課税期間に帳簿が採用した規則の組の版で行い、使った規則を記録する。
再評価は新しい判定として記録し、元の判定を 'Superseded' にして関係を残す（FR-TAX-014）。

適格請求書発行事業者の登録状況・仕入税額控除・経過措置（FR-TAX-010〜013）は P1 で、ここでは控除を評価しない
（'DeductionNotEvaluated'）。'TaxAssessment' と 'TaxState' の構成子は公開しない。
-}
module Owl.Domain.Tax
    ( TaxAssessmentId
    , TaxCategory (..)
    , DeductionEligibility (..)
    , TaxBasis (..)
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxAssessment
    , taxAssessmentId
    , taxAssessmentInput
    , taxAssessmentBasis
    , taxAssessmentRules
    , taxAssessmentEvaluatedAt
    , taxAssessmentStatus
    , needsReview
    , TaxState
    , emptyTaxState
    , findTaxAssessment
    , findTaxAssessmentsOf
    , TaxContext (..)
    , TaxCommand (..)
    , TaxEvent (..)
    , TaxError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.LegalRule
    ( LegalRuleRef (..)
    , ReviewStatus (..)
    , RuleGap
    , RuleId
    , RuleSet
    , RuleSetVersion
    , Subject (..)
    , ruleRef
    , selectRuleOverlapping
    )
import Owl.Domain.Shared.DateRange (rangeEnd, rangeStart)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Currency (..), Money (..))
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Ref (EntityRef)
import Owl.Domain.Shared.Validation (check, toEither)
import Owl.Domain.Taxpayer (PeriodProfile (..), TaxPeriodId)


type TaxAssessmentId = Id 'KTaxAssessment


-- | 消費税の課税区分。
data TaxCategory = Taxable | NonTaxable | NotSubjectToTax | ExportExempt
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 仕入税額控除の可否。P0 では評価しない。
data DeductionEligibility = DeductionNotEvaluated
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 判定の根拠となった規則。規則を選べなければその理由を持ち、判定は要確認になる。
data TaxBasis = RuleBasis LegalRuleRef | NoRuleBasis RuleGap
    deriving stock (Data, Eq, Generic, Show)


-- | 判定の内容。金額は書類の記載事項や利用者の判断から与える（計算の自動化は P1）。
data TaxAssessmentInput = TaxAssessmentInput
    { taxSubject :: EntityRef
    , taxPeriod :: TaxPeriodId
    , taxEvidence :: [Id 'KEvidence]
    , taxCategory :: TaxCategory
    , taxRate :: Maybe Rational
    , taxableAmount :: Maybe Money
    , taxAmount :: Maybe Money
    , taxRule :: RuleId
    -- ^ 判定に使う規則
    }
    deriving stock (Data, Eq, Generic, Show)


data TaxAssessmentStatus = CurrentAssessment | Superseded TaxAssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxAssessment = TaxAssessment
    { storedId :: TaxAssessmentId
    , storedInput :: TaxAssessmentInput
    , storedBasis :: TaxBasis
    , storedRules :: RuleSetVersion
    , storedEvaluatedAt :: UTCTime
    , storedStatus :: TaxAssessmentStatus
    }
    deriving stock (Data, Eq, Generic, Show)


taxAssessmentId :: TaxAssessment -> TaxAssessmentId
taxAssessmentId = storedId


taxAssessmentInput :: TaxAssessment -> TaxAssessmentInput
taxAssessmentInput = storedInput


taxAssessmentBasis :: TaxAssessment -> TaxBasis
taxAssessmentBasis = storedBasis


-- | 判定に使った規則の組の版（過去の判定はこの版で再現する）。
taxAssessmentRules :: TaxAssessment -> RuleSetVersion
taxAssessmentRules = storedRules


taxAssessmentEvaluatedAt :: TaxAssessment -> UTCTime
taxAssessmentEvaluatedAt = storedEvaluatedAt


taxAssessmentStatus :: TaxAssessment -> TaxAssessmentStatus
taxAssessmentStatus = storedStatus


-- | 規則を選べない、または下書きの規則による判定は要確認。
needsReview :: TaxAssessment -> Bool
needsReview t = case storedBasis t of
    RuleBasis (LegalRuleRef _ _ PrimarySourceChecked) -> False
    _ -> True


data TaxState = TaxState
    { assessments :: Map TaxAssessmentId TaxAssessment
    , bySubject :: Map EntityRef [TaxAssessmentId]
    -- ^ 新しい判定が先頭
    }
    deriving stock (Data, Eq, Generic, Show)


emptyTaxState :: TaxState
emptyTaxState = TaxState Map.empty Map.empty


findTaxAssessment :: TaxAssessmentId -> TaxState -> Maybe TaxAssessment
findTaxAssessment i = Map.lookup i . assessments


-- | 対象の判定（新しい判定が先頭）。
findTaxAssessmentsOf :: EntityRef -> TaxState -> [TaxAssessment]
findTaxAssessmentsOf ref s = [a | i <- Map.findWithDefault [] ref (bySubject s), Just a <- [Map.lookup i (assessments s)]]


data TaxContext = TaxContext
    { subjectExists :: EntityRef -> Bool
    , evidenceExists :: Id 'KEvidence -> Bool
    , profileOf :: TaxPeriodId -> Maybe PeriodProfile
    , ruleSetOf :: RuleSetVersion -> Maybe RuleSet
    }


data TaxCommand
    = AssessTax TaxAssessmentId TaxAssessmentInput UTCTime
    | ReassessTax TaxAssessmentId TaxAssessmentId TaxAssessmentInput UTCTime Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxEvent
    = TaxAssessed TaxAssessment
    | -- | 新しい判定と、置き換えた判定・理由
      TaxReassessed TaxAssessment TaxAssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxError
    = DuplicateTaxAssessmentId TaxAssessmentId
    | TaxAssessmentNotFound TaxAssessmentId
    | AlreadySuperseded TaxAssessmentId
    | DifferentSubject TaxAssessmentId
    | SubjectNotFound EntityRef
    | EvidenceNotFound (Id 'KEvidence)
    | TaxPeriodNotFound TaxPeriodId
    | RuleSetNotAdopted RuleSetVersion
    | InvalidTaxRate
    | InvalidAmount
    deriving stock (Data, Eq, Generic, Show)


decide :: TaxContext -> TaxCommand -> TaxState -> Either [TaxError] [TaxEvent]
decide context command state = case command of
    AssessTax i input at -> do
        assessment <- assess i input at
        pure [TaxAssessed assessment]
    ReassessTax i previous input at r -> case findTaxAssessment previous state of
        Nothing -> Left [TaxAssessmentNotFound previous]
        Just earlier -> do
            toEither $
                check (taxAssessmentStatus earlier == CurrentAssessment) (AlreadySuperseded previous)
                    *> check (taxSubject (taxAssessmentInput earlier) == taxSubject input) (DifferentSubject previous)
            assessment <- assess i input at
            pure [TaxReassessed assessment previous r]
    where
        assess i input at = do
            profile <-
                maybe (Left [TaxPeriodNotFound (taxPeriod input)]) Right (profileOf context (taxPeriod input))
            set <-
                maybe
                    (Left [RuleSetNotAdopted (profileRules profile)])
                    Right
                    (ruleSetOf context (profileRules profile))
            toEither $
                check (isNothing (findTaxAssessment i state)) (DuplicateTaxAssessmentId i)
                    *> check (subjectExists context (taxSubject input)) (SubjectNotFound (taxSubject input))
                    *> traverse_ (\e -> check (evidenceExists context e) (EvidenceNotFound e)) (taxEvidence input)
                    *> check (all (\r -> 0 <= r && r <= 1) (taxRate input)) InvalidTaxRate
                    *> check (all validAmount (taxableAmount input) && all validAmount (taxAmount input)) InvalidAmount
            let
                range = profileRange profile
                subject = Subject (Just (profileTaxpayerType profile)) Nothing Nothing
                basis =
                    either NoRuleBasis (RuleBasis . ruleRef) $
                        selectRuleOverlapping set (taxRule input) subject (rangeStart range) (rangeEnd range)
            pure (TaxAssessment i input basis (profileRules profile) at CurrentAssessment)
        validAmount m = currency m == JPY


applyEvent :: TaxState -> TaxEvent -> TaxState
applyEvent s = \case
    TaxAssessed a -> insert a s
    TaxReassessed a previous r ->
        insert
            a
            s
                { assessments =
                    Map.adjust (\old -> old {storedStatus = Superseded (taxAssessmentId a) r}) previous (assessments s)
                }
    where
        insert a st =
            st
                { assessments = Map.insert (taxAssessmentId a) a (assessments st)
                , bySubject =
                    Map.insertWith (<>) (taxSubject (taxAssessmentInput a)) [taxAssessmentId a] (bySubject st)
                }
