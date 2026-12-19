{- | 法定保存（設計書 6.20, FR-PRS-*・FR-ETX-*・FR-RET-*）の集約。

保存すべきこと（保存義務、"Domain.Preservation.Obligation"）、実際に行ったこと（保存措置、"Domain.Preservation.Measure"）、
ファイルの所在（"Domain.Storage"）を分けて持つ。評価（"Domain.Preservation.Compliance"）は規則（6.19）と
納税者の属性（6.18）から純粋関数で行い、結果と根拠を追記する。

* 期限を過ぎても自動で削除しない。削除できるかは 'releaseBlockers' で評価し直す（FR-RET-004）
* 評価は追記する。規則の版を足しても、記録した評価は変わらない（6.19.4）

集約と状態の構成子は公開しない。
-}
module Domain.Preservation
    ( module Domain.Preservation.Retention
    , module Domain.Preservation.Classification
    , module Domain.Preservation.Obligation
    , module Domain.Preservation.Measure
    , module Domain.Preservation.Practice
    , module Domain.Preservation.Compliance
    , ReleaseBlocker (..)
    , releaseBlockers
    , PreservationState
    , emptyPreservation
    , findClassification
    , classificationHistory
    , findObligation
    , findObligationsOf
    , findRecordsOf
    , findDeclaration
    , findAssessment
    , findAssessmentsOf
    , allClassifications
    , allObligations
    , allPreservationRecords
    , allDeclarations
    , allComplianceAssessments
    , EvidenceFacts (..)
    , PreservationContext (..)
    , PreservationCommand (..)
    , PreservationEvent (..)
    , PreservationError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import Data.Time.Clock (NominalDiffTime, UTCTime)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Evidence (AcquisitionMethod, DocumentKind, ScanInfo)
import Domain.LegalRule (LegalRuleRef, RuleSet, RuleSetVersion)
import Domain.Preservation.Classification
import Domain.Preservation.Compliance
import Domain.Preservation.Measure
import Domain.Preservation.Obligation
import Domain.Preservation.Practice
import Domain.Preservation.Retention
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)
import Domain.Storage (LocationId, VerificationResult (..))
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId)


-- | 削除（例外的な削除・所在の削除）を妨げる理由。空なら削除できる（6.20.6 canRelease）。
data ReleaseBlocker
    = NotClassified
    | NoObligationEstablished
    | ObligationStillActive ObligationId RetentionStatus
    deriving stock (Data, Eq, Generic, Show)


data PreservationState = PreservationState {
    classifications :: Map (Id 'KEvidence) (NonEmpty Classification)
    , obligations :: Map ObligationId PreservationObligation
    , obligationsByEvidence :: Map (Id 'KEvidence) (Set ObligationId)
    , records :: Map RecordId PreservationRecord
    , recordsByEvidence :: Map (Id 'KEvidence) [RecordId]
    , declarations :: Map TaxPeriodId (NonEmpty PracticeDeclaration)
    , assessments :: Map ComplianceId ComplianceAssessment
    , assessmentsByEvidence :: Map (Id 'KEvidence) [ComplianceId]
    -- ^ 新しい評価が先頭
    }
    deriving stock (Data, Eq, Generic, Show)


emptyPreservation :: PreservationState
emptyPreservation = PreservationState Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty


findClassification :: Id 'KEvidence -> PreservationState -> Maybe Classification
findClassification e = fmap NonEmpty.head . Map.lookup e . classifications


classificationHistory :: Id 'KEvidence -> PreservationState -> [Classification]
classificationHistory e = maybe [] toList . Map.lookup e . classifications


findObligation :: ObligationId -> PreservationState -> Maybe PreservationObligation
findObligation i = Map.lookup i . obligations


findObligationsOf :: Id 'KEvidence -> PreservationState -> [PreservationObligation]
findObligationsOf e s =
    [ o
    | i <- maybe [] Set.toList (Map.lookup e (obligationsByEvidence s))
    , Just o <- [Map.lookup i (obligations s)]
    ]


findRecordsOf :: Id 'KEvidence -> PreservationState -> [PreservationRecord]
findRecordsOf e s = [r | i <- Map.findWithDefault [] e (recordsByEvidence s), Just r <- [Map.lookup i (records s)]]


-- | 課税期間の最新の申告。
findDeclaration :: TaxPeriodId -> PreservationState -> Maybe PracticeDeclaration
findDeclaration p = fmap NonEmpty.head . Map.lookup p . declarations


findAssessment :: ComplianceId -> PreservationState -> Maybe ComplianceAssessment
findAssessment i = Map.lookup i . assessments


-- | すべての保存区分の履歴（証憑ごと、新しい記録が先頭。完全な税務調査向けの出力用）。
allClassifications :: PreservationState -> [(Id 'KEvidence, [Classification])]
allClassifications = map (fmap toList) . Map.toList . classifications


-- | すべての保存義務（義務 ID の順）。
allObligations :: PreservationState -> [PreservationObligation]
allObligations = Map.elems . obligations


-- | すべての保存措置の記録（記録 ID の順）。
allPreservationRecords :: PreservationState -> [PreservationRecord]
allPreservationRecords = Map.elems . records


-- | すべての運用の申告（課税期間ごと、新しい記録が先頭）。
allDeclarations :: PreservationState -> [(TaxPeriodId, [PracticeDeclaration])]
allDeclarations = map (fmap toList) . Map.toList . declarations


-- | すべての法定保存の評価（評価 ID の順）。
allComplianceAssessments :: PreservationState -> [ComplianceAssessment]
allComplianceAssessments = Map.elems . assessments


-- | 証憑の評価（新しい評価が先頭）。
findAssessmentsOf :: Id 'KEvidence -> PreservationState -> [ComplianceAssessment]
findAssessmentsOf e s =
    [ a
    | i <- Map.findWithDefault [] e (assessmentsByEvidence s)
    , Just a <- [Map.lookup i (assessments s)]
    ]


-- | 証憑について他の集約から読む事実。
data EvidenceFacts = EvidenceFacts {
    factAcquisition :: AcquisitionMethod
    , factAcquiredOn :: Day
    -- ^ 取得（授受）した日。電子取引の取引の日として使う
    , factScan :: Maybe ScanInfo
    -- ^ スキャンした原本の読み取りの事実（スキャナ保存の評価に使う）
    , factDocumentKind :: Maybe DocumentKind
    -- ^ 書類の業務上の種類（重要書類・一般書類の判定に使う）
    }


data PreservationContext = PreservationContext {
    evidenceFacts :: Id 'KEvidence -> Maybe EvidenceFacts
    , profileOf :: TaxPeriodId -> Maybe PeriodProfile
    , profileOn :: Day -> Maybe PeriodProfile
    , ruleSetOf :: RuleSetVersion -> Maybe RuleSet
    , businessYearOf :: PeriodProfile -> Maybe DateRange
    -- ^ 課税期間の属性が指す事業年度（個人は暦年）
    , locationFacts :: Id 'KEvidence -> [LocationFact]
    , locationOf :: LocationId -> Maybe (Id 'KEvidence)
    }


data PreservationCommand
    = -- | 'Nothing' なら取得経路から判定し、'Just' なら利用者の分類
      ClassifyEvidence (Id 'KEvidence) (Maybe (PreservationProfile, Reason))
    | EstablishObligation ObligationId (Id 'KEvidence) TaxPeriodId ObligationInput
    | RecalculateRetention ObligationId Reason
    | -- | 評価し直す日
      ReleaseObligation ObligationId Reason Day
    | RecordInspectionExport DateRange (Id 'KEvidence) VerificationResult PreservationRecord
    | RecordPreservation PreservationRecord
    | DeclarePractice TaxPeriodId PracticeDeclaration
    | -- | 評価の時刻・確認を新しいとみなす長さ・置き換える評価
      AssessCompliance ComplianceId (Id 'KEvidence) UTCTime NominalDiffTime (Maybe ComplianceId)
    deriving stock (Data, Eq, Generic, Show)


data PreservationEvent
    = EvidenceClassified (Id 'KEvidence) Classification
    | ObligationEstablished PreservationObligation
    | RetentionRecalculated ObligationId RetentionRecord
    | ObligationReleased ObligationId Reason [LegalRuleRef]
    | InspectionExported DateRange (Id 'KEvidence) VerificationResult
    | PreservationRecorded PreservationRecord
    | PracticeDeclared TaxPeriodId PracticeDeclaration
    | ComplianceAssessed ComplianceAssessment
    deriving stock (Data, Eq, Generic, Show)


data PreservationError
    = EvidenceNotFound (Id 'KEvidence)
    | ClassificationUnchanged (Id 'KEvidence)
    | UserClassificationPending
    | DuplicateObligationId ObligationId
    | ObligationNotFound ObligationId
    | TaxPeriodNotFound TaxPeriodId
    | RuleSetNotAdopted RuleSetVersion
    | BusinessYearNotFound TaxPeriodId
    | NotStatutory (Id 'KEvidence)
    | ObligationAlreadyReleased ObligationId
    | RetentionUnchanged ObligationId
    | -- | 保存義務が続く（E-PRS-002）
      ObligationActive ObligationId RetentionStatus
    | DuplicateRecordId RecordId
    | ObligationOfOtherEvidence ObligationId
    | LocationOfOtherEvidence LocationId
    | RegulationEvidenceNotFound (Id 'KEvidence)
    | BlankDetail
    | DuplicateComplianceId ComplianceId
    | ComplianceNotFound ComplianceId
    | -- | 置き換える評価が、その証憑の最新の評価でない
      SupersededNotLatest ComplianceId
    deriving stock (Data, Eq, Generic, Show)


{- | 削除できるかを評価し直す（6.20.6）。保存区分が未分類、法定の区分なのに保存義務がない、
現在の属性と規則で計算し直して期限内・要確認の保存義務がある、のいずれかなら削除できない。
-}
releaseBlockers
    :: PreservationContext -> Day -> Id 'KEvidence -> PreservationState -> [ReleaseBlocker]
releaseBlockers context today e state = case classifiedProfile <$> findClassification e state of
    Nothing -> [NotClassified]
    Just PendingClassification -> [NotClassified]
    Just NonStatutoryReference -> []
    Just _ -> case findObligationsOf e state of
        [] -> [NoObligationEstablished]
        os ->
            [ ObligationStillActive (obligationId o) status
            | o <- os
            , isActiveObligation o
            , let
                status = currentStatus o
            , not (isExpired status)
            ]
    where
        currentStatus o = case recalculate context o of
            Right record -> retentionStatus today (recordedResult record)
            Left _ -> RetentionNeedsReview []
        isExpired = \case
            Expired _ -> True
            _ -> False


-- | 課税期間の現在の属性と、その規則の組で保存期間を計算し直す。
recalculate
    :: PreservationContext -> PreservationObligation -> Either [PreservationError] RetentionRecord
recalculate context o = computeRetention context (obligationPeriod o) (obligationInput o) Nothing


computeRetention
    :: PreservationContext
    -> TaxPeriodId
    -> ObligationInput
    -> Maybe Reason
    -> Either [PreservationError] RetentionRecord
computeRetention context period input reason = do
    profile <- maybe (Left [TaxPeriodNotFound period]) Right (profileOf context period)
    set <-
        maybe
            (Left [RuleSetNotAdopted (profileRules profile)])
            Right
            (ruleSetOf context (profileRules profile))
    year <- maybe (Left [BusinessYearNotFound period]) Right (businessYearOf context profile)
    pure (calculateWith set (profileRules profile) (retentionInputFor profile year input) reason)


decide
    :: PreservationContext
    -> PreservationCommand
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
decide context command state = case command of
    ClassifyEvidence e requested -> withEvidence e \facts -> do
        classification <- case requested of
            Nothing -> Right (deriveClassification (factAcquisition facts))
            Just (PendingClassification, _) -> Left [UserClassificationPending]
            Just (profile, r) -> Right (Classification profile (ClassifiedByUser r))
        if (classifiedProfile <$> findClassification e state) == Just (classifiedProfile classification)
            then Left [ClassificationUnchanged e]
            else Right [EvidenceClassified e classification]
    EstablishObligation i e period input -> withEvidence e \_ -> do
        toEither $
            check (isNothing (findObligation i state)) (DuplicateObligationId i)
                *> check
                    ((classifiedProfile <$> findClassification e state) /= Just NonStatutoryReference)
                    (NotStatutory e)
        record <- computeRetention context period input Nothing
        pure [ObligationEstablished (establishObligation i e period input record)]
    RecalculateRetention i r -> withActiveObligation i \o -> do
        record <- computeRetention context (obligationPeriod o) (obligationInput o) (Just r)
        let
            previous = latestRetention o
        if recordedResult previous == recordedResult record && recordedInput previous == recordedInput record
            then Left [RetentionUnchanged i]
            else Right [RetentionRecalculated i record]
    ReleaseObligation i r today -> withActiveObligation i \o -> do
        record <- recalculate context o
        case retentionStatus today (recordedResult record) of
            Expired _ -> Right [ObligationReleased i r (retentionRefs (recordedResult record))]
            status -> Left [ObligationActive i status]
    RecordInspectionExport period e result record -> withEvidence e \_ -> do
        measures <- case result of
            Passed ->
                decide
                    context
                    (RecordPreservation record {recordEvidence = e, recordMeasure = ExportedForInspection})
                    state
            _ -> Right []
        pure (InspectionExported period e result : measures)
    RecordPreservation record -> withEvidence (recordEvidence record) \_ ->
        toEither $
            [PreservationRecorded record]
                <$ ( check (Map.notMember (recordId record) (records state)) (DuplicateRecordId (recordId record))
                        *> check (not (T.null (T.strip (recordDetail record)))) BlankDetail
                        *> traverse_
                            ( \o ->
                                check
                                    ((obligationEvidence <$> findObligation o state) == Just (recordEvidence record))
                                    (ObligationOfOtherEvidence o)
                            )
                            (recordObligation record)
                        *> traverse_
                            (\l -> check (locationOf context l == Just (recordEvidence record)) (LocationOfOtherEvidence l))
                            (recordLocation record)
                        *> case recordMeasure record of
                            TamperPrevention (ProcessingRegulation regulation) ->
                                check (isJust (evidenceFacts context regulation)) (RegulationEvidenceNotFound regulation)
                            _ -> pure ()
                   )
    DeclarePractice period declaration -> case profileOf context period of
        Nothing -> Left [TaxPeriodNotFound period]
        Just _ -> Right [PracticeDeclared period declaration]
    AssessCompliance i e at freshness supersedes -> withEvidence e \facts -> do
        toEither $
            check (Map.notMember i (assessments state)) (DuplicateComplianceId i)
                *> traverse_ (latestOf e) supersedes
        let
            day = factAcquiredOn facts
            taxProfile = profileOn context day
            set = taxProfile >>= ruleSetOf context . profileRules
            input =
                ComplianceInput {
                    ciClassification = classifiedProfile <$> findClassification e state
                    , ciObligations = findObligationsOf e state
                    , ciRecords = findRecordsOf e state
                    , ciTaxProfile = taxProfile
                    , ciDeclaration = taxProfile >>= \p -> findDeclaration (profilePeriod p) state
                    , ciLocations = locationFacts context e
                    , ciTransactionDay = day
                    , ciNow = at
                    , ciFreshness = freshness
                    , ciScan = factScan facts
                    , ciDocumentKind = factDocumentKind facts
                    }
            (result, refs, findings) = assessCompliance set input
        pure
            [ ComplianceAssessed
                ComplianceAssessment {
                    complianceId = i
                    , complianceEvidence = e
                    , complianceResult = result
                    , complianceRules = refs
                    , complianceRuleSet = profileRules <$> taxProfile
                    , complianceFindings = findings
                    , complianceLocations = ciLocations input
                    , complianceEvaluatedAt = at
                    , complianceSupersedes = supersedes
                    }
            ]
    where
        withEvidence e k = maybe (Left [EvidenceNotFound e]) k (evidenceFacts context e)
        withActiveObligation i k = case findObligation i state of
            Nothing -> Left [ObligationNotFound i]
            Just o -> case obligationStatus o of
                Released _ _ -> Left [ObligationAlreadyReleased i]
                ActiveObligation -> k o
        latestOf e c = case findAssessment c state of
            Nothing -> check False (ComplianceNotFound c)
            Just a ->
                check
                    (complianceEvidence a == e && fmap complianceId (listToMaybe (findAssessmentsOf e state)) == Just c)
                    (SupersededNotLatest c)


applyEvent :: PreservationState -> PreservationEvent -> PreservationState
applyEvent s = \case
    EvidenceClassified e c -> s {classifications = Map.insertWith (<>) e (c :| []) (classifications s)}
    ObligationEstablished o ->
        s {
            obligations = Map.insert (obligationId o) o (obligations s)
            , obligationsByEvidence =
                Map.insertWith
                    Set.union
                    (obligationEvidence o)
                    (Set.singleton (obligationId o))
                    (obligationsByEvidence s)
            }
    RetentionRecalculated i record -> onObligation i (addRetention record)
    ObligationReleased i r refs -> onObligation i (releaseObligation r refs)
    InspectionExported {} -> s
    PreservationRecorded r ->
        s {
            records = Map.insert (recordId r) r (records s)
            , recordsByEvidence = Map.insertWith (<>) (recordEvidence r) [recordId r] (recordsByEvidence s)
            }
    PracticeDeclared p d -> s {declarations = Map.insertWith (<>) p (d :| []) (declarations s)}
    ComplianceAssessed a ->
        s {
            assessments = Map.insert (complianceId a) a (assessments s)
            , assessmentsByEvidence =
                Map.insertWith (<>) (complianceEvidence a) [complianceId a] (assessmentsByEvidence s)
            }
    where
        onObligation i f = s {obligations = Map.adjust f i (obligations s)}
