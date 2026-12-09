{- | 法定保存の評価（設計書 6.20.4, FR-PRS-005, FR-ETX-*）。純粋関数と、評価の記録（値オブジェクト）。

判断できない条件（規則の欠落・下書き・前提の欠落・未回答の申告・未確認や古い確認）があれば適合にしない（'NeedsReview'）。
保存先があること、ハッシュが一致すること、追記型の記録であることだけでは適合にしない（FR-PRS-005, FR-ETX-002）。
要件ごとの所見（'Finding'）を、満たした・満たさない・判断できないに分けて返す。
-}
module Owl.Domain.Preservation.Compliance
    ( ComplianceId
    , LocationFact (..)
    , Requirement (..)
    , Problem (..)
    , Finding (..)
    , ComplianceResult (..)
    , ComplianceInput (..)
    , assessCompliance
    , ComplianceAssessment (..)
    )
where

import Data.Data (Data)
import Data.Maybe (mapMaybe)
import Data.Time.Calendar (Day)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.LegalRule
    ( Condition
    , LegalRule (..)
    , LegalRuleRef
    , RuleGap
    , RuleId
    , RuleSet
    , RuleSetVersion
    , RuleValue (..)
    , Subject (..)
    , ruleRef
    , selectRule
    )
import Owl.Domain.Preservation.Classification (PreservationProfile (..))
import Owl.Domain.Preservation.Measure
    ( MeasureKind (..)
    , PreservationRecord (..)
    , isRecognizedTamperMeasure
    )
import Owl.Domain.Preservation.Obligation
import Owl.Domain.Preservation.Practice
import Owl.Domain.Preservation.Retention (RetentionGap, retentionGaps, retentionRefs)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Money (..))
import Owl.Domain.Storage (Availability (..), LocationId)
import Owl.Domain.Taxpayer (PeriodProfile (..))


type ComplianceId = Id 'KCompliance


-- | 所在の状態の事実（"Owl.Domain.Storage" から読む）。
data LocationFact = LocationFact
    { factLocation :: LocationId
    , factAvailability :: Availability
    , factObservedAt :: UTCTime
    , factVerifiedAt :: Maybe UTCTime
    -- ^ 内容のハッシュの一致を最後に確認した時刻
    }
    deriving stock (Data, Eq, Generic, Show)


data Requirement
    = ClassifiedRequirement
    | ObligationRequirement
    | RetentionRequirement
    | OriginalRequirement
    | TamperRequirement
    | SearchRequirement
    | DeclaredCondition Condition
    | -- | 規則を選べない（規則の前提を評価できない）
      RuleRequirement RuleId
    | -- | OWL が要件を評価しない保存区分
      ProfileRequirement PreservationProfile
    deriving stock (Data, Eq, Generic, Show)


data Problem
    = Unclassified
    | NoObligation
    | RetentionProblem [RetentionGap]
    | RuleProblem RuleGap
    | UnexpectedRuleValue RuleId
    | TaxPeriodUnknown
    | NoOriginalLocation
    | OriginalState Availability
    | OriginalNotVerified
    | VerificationStale UTCTime
    | NoTamperMeasure
    | UnrecognizedTamperMeasure
    | NoDeclaration
    | ConditionDenied
    | ConditionUnanswered
    | BaseSalesUnknown
    | BaseSalesExceed Money Money
    | NoSearchCapability
    | NotEvaluatedByOwl
    deriving stock (Data, Eq, Generic, Show)


data Finding
    = Satisfied Requirement
    | Unsatisfied Requirement Problem
    | Undetermined Requirement Problem
    deriving stock (Data, Eq, Generic, Show)


data ComplianceResult
    = Compliant
    | PartiallyCompliant
    | NonCompliant
    | NotApplicable
    | NeedsReview
    | NotEvaluated
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 評価の入力（他の集約から集めた事実）。
data ComplianceInput = ComplianceInput
    { ciClassification :: Maybe PreservationProfile
    , ciObligations :: [PreservationObligation]
    , ciRecords :: [PreservationRecord]
    , ciTaxProfile :: Maybe PeriodProfile
    -- ^ 取引の日を含む課税期間の属性
    , ciDeclaration :: Maybe PracticeDeclaration
    , ciLocations :: [LocationFact]
    , ciTransactionDay :: Day
    , ciNow :: UTCTime
    , ciFreshness :: NominalDiffTime
    -- ^ 原本の確認を新しいとみなす長さ
    }


-- | 評価の記録（追記のみ。FR-PRS-005 の根拠を含む）。
data ComplianceAssessment = ComplianceAssessment
    { complianceId :: ComplianceId
    , complianceEvidence :: Id 'KEvidence
    , complianceResult :: ComplianceResult
    , complianceRules :: [LegalRuleRef]
    , complianceRuleSet :: Maybe RuleSetVersion
    , complianceFindings :: [Finding]
    , complianceLocations :: [LocationFact]
    , complianceEvaluatedAt :: UTCTime
    , complianceSupersedes :: Maybe ComplianceId
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 評価。結果・使った規則・要件ごとの所見を返す。

規則の組がなければ規則に依存する要件はすべて要確認。電子取引以外の法定の保存区分は、OWL が要件を評価しないので要確認。
-}
assessCompliance
    :: Maybe RuleSet -> ComplianceInput -> (ComplianceResult, [LegalRuleRef], [Finding])
assessCompliance set input = (resultOf (ciClassification input) findings, refs, findings)
    where
        (refs, findings) = case ciClassification input of
            Nothing -> ([], [Undetermined ClassifiedRequirement Unclassified])
            Just PendingClassification -> ([], [Undetermined ClassifiedRequirement Unclassified])
            Just NonStatutoryReference -> ([], [Satisfied ClassifiedRequirement])
            Just ElectronicTransactionPreservation -> electronic set input
            Just other ->
                ( obligationRefs input
                , Satisfied ClassifiedRequirement
                    : obligationFindings input
                        <> [Undetermined (ProfileRequirement other) NotEvaluatedByOwl]
                )


-- | 所見から結果を決める（6.20.4 の表）。
resultOf :: Maybe PreservationProfile -> [Finding] -> ComplianceResult
resultOf profile findings
    | profile == Just NonStatutoryReference = NotApplicable
    | any brokenOriginal findings = NonCompliant
    | any undetermined findings = NeedsReview
    | not (any unsatisfied findings) = Compliant
    | any measureSatisfied findings = PartiallyCompliant
    | otherwise = NonCompliant
    where
        brokenOriginal = \case
            Unsatisfied OriginalRequirement (OriginalState _) -> True
            _ -> False
        undetermined = \case Undetermined _ _ -> True; _ -> False
        unsatisfied = \case Unsatisfied _ _ -> True; _ -> False
        measureSatisfied = \case
            Satisfied r -> r `elem` [OriginalRequirement, TamperRequirement, SearchRequirement]
            _ -> False


activeResults :: ComplianceInput -> [RetentionRecord]
activeResults input = [latestRetention o | o <- ciObligations input, isActiveObligation o]


obligationRefs :: ComplianceInput -> [LegalRuleRef]
obligationRefs = concatMap (retentionRefs . recordedResult) . activeResults


obligationFindings :: ComplianceInput -> [Finding]
obligationFindings input = case activeResults input of
    [] -> [Unsatisfied ObligationRequirement NoObligation]
    results ->
        Satisfied ObligationRequirement
            : case concatMap (retentionGaps . recordedResult) results of
                [] -> [Satisfied RetentionRequirement]
                gaps -> [Undetermined RetentionRequirement (RetentionProblem gaps)]


-- | 電子取引データの要件（規則 4 条 1 項）：保存義務・原本・真実性・見読性などの前提・検索要件。
electronic :: Maybe RuleSet -> ComplianceInput -> ([LegalRuleRef], [Finding])
electronic set input =
    ( obligationRefs input <> baseRefs <> searchRefs
    , Satisfied ClassifiedRequirement
        : obligationFindings input
            <> [originalFinding input]
            <> [tamperFinding (ciRecords input) | not graced]
            <> baseFindings
            <> searchFindings
    )
    where
        (baseRefs, baseFindings) = case selectFor set input etxPreservationRule of
            Left problem -> ([], [Undetermined (RuleRequirement etxPreservationRule) problem])
            Right rule -> ([ruleRef rule], conditionsOf input rule)
        (searchRefs, searchFindings, graced) = searchFindingsOf set input


selectFor :: Maybe RuleSet -> ComplianceInput -> RuleId -> Either Problem LegalRule
selectFor set input i = case set of
    Nothing -> Left TaxPeriodUnknown
    Just s -> either (Left . RuleProblem) Right (selectRule s i subject (ciTransactionDay input))
    where
        subject = Subject (profileTaxpayerType <$> ciTaxProfile input) Nothing Nothing


-- | 規則の前提への回答。未回答は判断できない。
conditionsOf :: ComplianceInput -> LegalRule -> [Finding]
conditionsOf input rule = map answer (preconditions rule)
    where
        answers = maybe Map.empty declaredAnswers (ciDeclaration input)
        answer c = case Map.lookup c answers of
            Just True -> Satisfied (DeclaredCondition c)
            Just False -> Unsatisfied (DeclaredCondition c) ConditionDenied
            Nothing -> Undetermined (DeclaredCondition c) ConditionUnanswered


-- | 原本：確認済み（又は接続中）で、内容のハッシュの確認が新しい所在が一つでもあること。過去の確認を現在の状態としない。
originalFinding :: ComplianceInput -> Finding
originalFinding input = case ciLocations input of
    [] -> Unsatisfied OriginalRequirement NoOriginalLocation
    facts
        | any (\f -> usable f && fresh f) facts -> Satisfied OriginalRequirement
        | a : _ <- [factAvailability f | f <- facts, factAvailability f `elem` [Missing, Corrupted]] ->
            Unsatisfied OriginalRequirement (OriginalState a)
        | t : _ <- latestFirst (mapMaybe factVerifiedAt facts) ->
            Undetermined OriginalRequirement (VerificationStale t)
        | otherwise -> Undetermined OriginalRequirement OriginalNotVerified
    where
        usable f = factAvailability f `elem` [Verified, Online]
        fresh f = case factVerifiedAt f of
            Just t -> t <= ciNow input && diffUTCTime (ciNow input) t <= ciFreshness input
            Nothing -> False
        latestFirst ts = [maximum ts | not (null ts)]


tamperFinding :: [PreservationRecord] -> Finding
tamperFinding records
    | any isRecognizedTamperMeasure measures = Satisfied TamperRequirement
    | null measures = Unsatisfied TamperRequirement NoTamperMeasure
    | otherwise = Undetermined TamperRequirement UnrecognizedTamperMeasure
    where
        measures = [m | r <- records, TamperPrevention m <- [recordMeasure r]]


-- | 検索要件。猶予措置を選んだときは、真実性の措置を求めない（第 3 の値が真）。
searchFindingsOf :: Maybe RuleSet -> ComplianceInput -> ([LegalRuleRef], [Finding], Bool)
searchFindingsOf set input = case declaredArrangement <$> ciDeclaration input of
    Nothing -> ([], [Undetermined SearchRequirement NoDeclaration], False)
    Just SearchFunction
        | any ((== SearchIndexBuilt) . recordMeasure) (ciRecords input) ->
            ([], [Satisfied SearchRequirement], False)
        | otherwise -> ([], [Unsatisfied SearchRequirement NoSearchCapability], False)
    Just SalesThresholdExemption -> case selectFor set input salesLimitRule of
        Left problem -> ([], [Undetermined SearchRequirement problem], False)
        Right rule -> ([ruleRef rule], salesFinding rule : conditionsOf input rule, False)
    Just OrganizedPaperOutput -> flagRule organizedOutputRule False
    Just GraceMeasure -> flagRule graceMeasureRule True
    Just (OtherException _) -> ([], [Undetermined SearchRequirement NotEvaluatedByOwl], False)
    where
        salesFinding rule = case (value rule, ciTaxProfile input >>= profileBaseSales) of
            (Threshold limit, Just base)
                | currency base /= currency limit ->
                    Undetermined SearchRequirement (UnexpectedRuleValue salesLimitRule)
                | minor base <= minor limit -> Satisfied SearchRequirement
                | otherwise -> Unsatisfied SearchRequirement (BaseSalesExceed base limit)
            (Threshold _, Nothing) -> Undetermined SearchRequirement BaseSalesUnknown
            _ -> Undetermined SearchRequirement (UnexpectedRuleValue salesLimitRule)
        flagRule i graced = case selectFor set input i of
            Left problem -> ([], [Undetermined SearchRequirement problem], False)
            Right rule -> case value rule of
                Flag True -> ([ruleRef rule], Satisfied SearchRequirement : conditionsOf input rule, graced)
                _ -> ([ruleRef rule], [Undetermined SearchRequirement (UnexpectedRuleValue i)], False)
