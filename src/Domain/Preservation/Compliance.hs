{- | 法定保存の評価（設計書 6.20.4, FR-PRS-005, FR-ETX-*）。純粋関数と、評価の記録（値オブジェクト）。

判断できない条件（規則の欠落・下書き・前提の欠落・未回答の申告・未確認や古い確認）があれば適合にしない（'NeedsReview'）。
保存先があること、ハッシュが一致すること、追記型の記録であることだけでは適合にしない（FR-PRS-005, FR-ETX-002）。
要件ごとの所見（'Finding'）を、満たした・満たさない・判断できないに分けて返す。
-}
module Domain.Preservation.Compliance
    ( ComplianceId
    , LocationFact (..)
    , Requirement (..)
    , Problem (..)
    , Finding (..)
    , ComplianceResult (..)
    , ComplianceInput (..)
    , assessCompliance
    , ComplianceAssessment (..)
    , ScannerDocumentClass (..)
    , scannerDocumentClass
    , PaperDisposalAssessment (..)
    , assessPaperDisposal
    )
where

import Data.Data (Data)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Evidence (AcquisitionMethod (..), DocumentKind (..), ScanColor (..), ScanInfo (..))
import Domain.LegalRule
    ( Condition (..)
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
import Domain.Preservation.Classification (PreservationProfile (..))
import Domain.Preservation.Measure
    ( MeasureKind (..)
    , PreservationRecord (..)
    , TamperMeasure (..)
    , isRecognizedTamperMeasure
    )
import Domain.Preservation.Obligation
import Domain.Preservation.Practice
import Domain.Preservation.Retention (RetentionGap, retentionGaps, retentionRefs)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Storage (Availability (..), LocationId)
import Domain.Taxpayer (PeriodProfile (..))


type ComplianceId = Id 'KCompliance


-- | 所在の状態の事実（"Domain.Storage" から読む）。
data LocationFact = LocationFact {
    factLocation :: LocationId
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
    | -- | スキャナ保存の書類の区分（重要書類・一般書類）
      ScannerClassRequirement
    | ScannerResolutionRequirement
    | ScannerGradationRequirement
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
    | -- | 重要書類か一般書類かを決められない
      DocumentClassUnknown
    | -- | スキャンの読み取りの事実が記録されていない
      ScanInfoMissing
    | -- | スキャンの読み取りの事実の項目が分からない
      ScanValueUnknown Text
    | -- | 実際の解像度（dpi）と、規則の下限
      ResolutionTooLow Int Int
    | -- | 実際の階調数と、規則の下限
      GradationTooLow Int Int
    | -- | 重要書類はカラー画像で読み取る
      ColorScanRequired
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
data ComplianceInput = ComplianceInput {
    ciClassification :: Maybe PreservationProfile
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
    , ciScan :: Maybe ScanInfo
    -- ^ スキャンした原本の読み取りの事実（スキャナ保存の評価に使う）
    , ciDocumentKind :: Maybe DocumentKind
    -- ^ 書類の業務上の種類（重要書類・一般書類の判定に使う）
    }


-- | 評価の記録（追記のみ。FR-PRS-005 の根拠を含む）。
data ComplianceAssessment = ComplianceAssessment {
    complianceId :: ComplianceId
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
            Just ScannerPreservation -> scanner set input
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
            Satisfied r ->
                r
                    `elem` [ OriginalRequirement
                           , TamperRequirement
                           , SearchRequirement
                           , ScannerResolutionRequirement
                           , ScannerGradationRequirement
                           ]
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


-- * スキャナ保存（設計書 6.20.9, FR-SCN-001・002）


-- | スキャナ保存の書類の区分。重要書類は資金・物の流れに直結する書類、一般書類はそれ以外で国税庁長官が定めるもの。
data ScannerDocumentClass = ImportantDocument | GeneralDocument
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 書類の業務上の種類から区分を決める（国税庁の案内の例による）。

重要書類の例：契約書・納品書・請求書・領収書。一般書類の例：見積書・注文書・検収書。
自由記述の種類は決められないので 'Nothing'（評価は要確認）。
-}
scannerDocumentClass :: DocumentKind -> Maybe ScannerDocumentClass
scannerDocumentClass = \case
    Invoice -> Just ImportantDocument
    Receipt -> Just ImportantDocument
    CreditNote -> Just ImportantDocument
    DebitNote -> Just ImportantDocument
    DeliveryNote -> Just ImportantDocument
    Contract -> Just ImportantDocument
    BankStatement -> Just ImportantDocument
    CardStatement -> Just ImportantDocument
    PaymentNotice -> Just ImportantDocument
    PurchaseOrder -> Just GeneralDocument
    OtherBusinessDocument _ -> Nothing


{- | 紙の原本の廃棄の評価（FR-SCN-002）。

OWL の判定だけで廃棄を勧めない。要件を満たした評価でも、廃棄するかどうかは
利用者が要件と運用を確認して決めることとして、満たしたことだけを示す。
-}
data PaperDisposalAssessment
    = -- | 法令上の保存義務がない区分（廃棄の評価の対象でない）
      PaperDisposalNotAssessed
    | PaperDisposalRequirementsUnmet
    | PaperDisposalNeedsReview
    | -- | スキャナ保存の要件を満たした評価がある（廃棄の勧めではない）
      PaperDisposalRequirementsMet
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


assessPaperDisposal :: ComplianceResult -> PaperDisposalAssessment
assessPaperDisposal = \case
    Compliant -> PaperDisposalRequirementsMet
    PartiallyCompliant -> PaperDisposalRequirementsUnmet
    NonCompliant -> PaperDisposalRequirementsUnmet
    NotApplicable -> PaperDisposalNotAssessed
    NeedsReview -> PaperDisposalNeedsReview
    NotEvaluated -> PaperDisposalNeedsReview


{- | スキャナ保存の要件（施行規則 2 条 6 項・7 項）。電子取引データの要件で代用しない。

入力期間・タイムスタンプ又は入力確認・訂正削除の履歴・相互関連性（重要書類）・
事務手続書類の備付け（一般書類）・見読性・システム概要書は、規則の前提への
利用者の申告で評価する。訂正削除の履歴・タイムスタンプの保存措置の記録があれば、
申告がなくてもその前提を満たしたものとして扱う（明示的に否と答えた場合は否を優先する）。
解像度・階調の下限は規則のデータから読む。
-}
scanner :: Maybe RuleSet -> ComplianceInput -> ([LegalRuleRef], [Finding])
scanner set input =
    ( obligationRefs input <> classRefs <> resolutionRefs <> gradationRefs
    , Satisfied ClassifiedRequirement
        : obligationFindings input
            <> [originalFinding input]
            <> classFindings
            <> [resolutionFinding]
            <> [gradationFinding]
            <> [searchFinding]
    )
    where
        documentClass = ciDocumentKind input >>= scannerDocumentClass
        (classRefs, classFindings) = case documentClass of
            Nothing -> ([], [Undetermined ScannerClassRequirement DocumentClassUnknown])
            Just cls -> case selectScannerFor set input (ruleFor cls) of
                Left problem -> ([], [Undetermined (RuleRequirement (ruleFor cls)) problem])
                Right rule -> case value rule of
                    Flag True ->
                        ( [ruleRef rule]
                        , Satisfied ScannerClassRequirement : scannerConditions input rule
                        )
                    _ ->
                        ([ruleRef rule], [Undetermined (RuleRequirement (ruleFor cls)) (UnexpectedRuleValue (ruleFor cls))])
        ruleFor = \case
            ImportantDocument -> scannerImportantRule
            GeneralDocument -> scannerGeneralRule
        (resolutionRefs, resolutionFinding) = minimumFinding scannerResolutionRule ScannerResolutionRequirement $
            \required scan -> case scanResolutionDpi scan of
                Nothing -> Undetermined ScannerResolutionRequirement (ScanValueUnknown "resolution-dpi")
                Just dpi
                    | dpi >= required -> Satisfied ScannerResolutionRequirement
                    | otherwise -> Unsatisfied ScannerResolutionRequirement (ResolutionTooLow dpi required)
        (gradationRefs, gradationFinding) = minimumFinding scannerGradationRule ScannerGradationRequirement $
            \required scan -> case (scanGradationLevels scan, scanColor scan, documentClass) of
                (Nothing, _, _) -> Undetermined ScannerGradationRequirement (ScanValueUnknown "gradation-levels")
                (_, Nothing, _) -> Undetermined ScannerGradationRequirement (ScanValueUnknown "color")
                (_, _, Nothing) -> Undetermined ScannerGradationRequirement DocumentClassUnknown
                (Just levels, Just color, Just cls)
                    | levels < required -> Unsatisfied ScannerGradationRequirement (GradationTooLow levels required)
                    | cls == ImportantDocument && color /= ColorScan ->
                        Unsatisfied ScannerGradationRequirement ColorScanRequired
                    | otherwise -> Satisfied ScannerGradationRequirement
        minimumFinding i requirement check = case selectScannerFor set input i of
            Left problem -> ([], Undetermined requirement problem)
            Right rule -> case value rule of
                MinimumCount required -> case ciScan input of
                    Nothing -> ([ruleRef rule], Undetermined requirement ScanInfoMissing)
                    Just scan -> ([ruleRef rule], check required scan)
                _ -> ([ruleRef rule], Undetermined requirement (UnexpectedRuleValue i))
        searchFinding
            | any ((== SearchIndexBuilt) . recordMeasure) (ciRecords input) = Satisfied SearchRequirement
            | otherwise = Unsatisfied SearchRequirement NoSearchCapability


-- | スキャナ保存の規則の前提への回答。保存措置の記録で裏付けられる前提は、申告がなくても満たす。
scannerConditions :: ComplianceInput -> LegalRule -> [Finding]
scannerConditions input rule = map answer (preconditions rule)
    where
        answers = maybe Map.empty declaredAnswers (ciDeclaration input)
        measures = [m | r <- ciRecords input, TamperPrevention m <- [recordMeasure r]]
        backed c
            | c == Condition "scanner.correction-history" = CorrectionHistorySystem `elem` measures
            | c == Condition "scanner.timestamp-or-input-confirmation" =
                any (`elem` measures) [TimestampApplied, TimestampReceived]
            | otherwise = False
        answer c = case Map.lookup c answers of
            Just True -> Satisfied (DeclaredCondition c)
            Just False -> Unsatisfied (DeclaredCondition c) ConditionDenied
            Nothing
                | backed c -> Satisfied (DeclaredCondition c)
                | otherwise -> Undetermined (DeclaredCondition c) ConditionUnanswered


-- | スキャナ保存の規則の選択。対象は取得経路（スキャンした紙）で限定されている。
selectScannerFor :: Maybe RuleSet -> ComplianceInput -> RuleId -> Either Problem LegalRule
selectScannerFor set input i = case set of
    Nothing -> Left TaxPeriodUnknown
    Just s -> either (Left . RuleProblem) Right (selectRule s i subject (ciTransactionDay input))
    where
        subject = Subject (profileTaxpayerType <$> ciTaxProfile input) Nothing (Just ScannedPaper)
