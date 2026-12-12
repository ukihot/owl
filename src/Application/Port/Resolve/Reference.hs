{- | 参照の詰め替え：短縮 ID・仕訳明細・関連付けの対象と、応答に使う表示形式（Port）。

短縮 ID は既知の識別子の中から一意に解決し、候補が複数あれば曖昧として拒否する
（誤った記録を参照しない。CLAUDE.md §7）。応答の表示形式は、帳簿内の同種の識別子と
衝突する場合に限り桁を増やし、そのまま次のリクエストで解決できるようにする（UX-014, UX-015）。
-}
module Application.Port.Resolve.Reference
    ( resolveEntry
    , resolveFact
    , resolveDecision
    , resolveEvidence
    , resolveClearing
    , resolveFactLink
    , resolveEvidenceLink
    , resolveWaiver
    , resolveObservation
    , resolveImport
    , resolveProfile
    , resolveReconciliation
    , resolveResource
    , resolveOffice
    , resolveContract
    , resolveCounterparty
    , findCounterpartyByName
    , resolveStatementItem
    , resolveReport
    , resolveAssessment
    , resolveClose
    , resolveLine
    , resolveSubject
    , displayEntryIn
    , displayFactIn
    , displayDecisionIn
    , displayAssessmentIn
    , displayEvidenceIn
    , displayClearingIn
    , displayFactLinkIn
    , displayEvidenceLinkIn
    , displayWaiverIn
    , displayLineIn
    , displayCloseIn
    , displayReportIn
    , displayReconciliationIn
    , displayResourceIn
    , displayOfficeIn
    , displayContractIn
    , displayCounterpartyIn
    , displayObservationIn
    , displayImportIn
    , displayProfile
    )
where

import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Error
import Domain.Asset (AssetState, ResourceId, allResources, resourceId)
import Domain.Book
    ( BookState
    , bookAssessments
    , bookDecisions
    , bookFacts
    , bookIngestion
    , bookLedger
    )
import Domain.Clearing (ClearingId, ClearingState, clearingId, findAllClearings)
import Domain.Closing (CloseId, ClosingState, allCloses, closeId)
import Domain.Contract (ContractId, ContractState, contractId, findAllContracts)
import Domain.Counterparty
    ( CounterpartyId
    , CounterpartyInput (..)
    , CounterpartyState
    , counterpartyContent
    , counterpartyId
    , findAllCounterparties
    , isActive
    )
import Domain.Decision (DecisionId, DecisionState, allDecisions, decisionId)
import Domain.Evidence
    ( EvidenceId
    , EvidenceState
    , LinkId
    , evidenceId
    , findAllEvidence
    , findAllLinks
    , findAllWaivers
    , linkId
    , waiverId
    )
import Domain.Fact (FactId, FactState, allFactLinks, allFacts, factId, factLinkId)
import Domain.Ingestion
    ( ImportId
    , IngestionState
    , ObservationId
    , ProfileRef (..)
    , allImports
    , allObservations
    , allProfiles
    , importId
    , observationId
    )
import Domain.Ledger.Journal
    ( EntryId
    , LedgerState
    , entryId
    , findDraftEntries
    , findPostedEntries
    )
import Domain.Office (OfficeId, OfficeState, findAllOffices, officeId)
import Domain.Reconciliation
    ( ReconciliationId
    , ReconciliationState
    , allReconciliations
    , reconciliationId
    )
import Domain.Reporting (ReportId, ReportState, allReports, finalizedId)
import Domain.Shared.Id (HasPrefix, Id, Kind (..), LineId (..))
import Domain.Shared.IdResolution (ResolutionResult (..), displayIdAmong, resolveId)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Assessment qualified as A


resolveEntry :: LedgerState -> Text -> Either [RequestError] EntryId
resolveEntry = resolveAmong . entryIds


resolveFact :: FactState -> Text -> Either [RequestError] FactId
resolveFact = resolveAmong . factIds


resolveDecision :: DecisionState -> Text -> Either [RequestError] DecisionId
resolveDecision = resolveAmong . decisionIds


resolveEvidence :: EvidenceState -> Text -> Either [RequestError] EvidenceId
resolveEvidence = resolveAmong . evidenceIds


resolveClearing :: ClearingState -> Text -> Either [RequestError] ClearingId
resolveClearing = resolveAmong . clearingIds


-- | 証憑の関連付け。経済的事実の間の関係とは別の集合から解決する。
resolveEvidenceLink :: EvidenceState -> Text -> Either [RequestError] LinkId
resolveEvidenceLink = resolveAmong . evidenceLinkIds


-- | 証憑不要・取得不能の宣言。
resolveWaiver :: EvidenceState -> Text -> Either [RequestError] LinkId
resolveWaiver = resolveAmong . waiverIds


-- | 経済的事実の間の関係。証憑の関連付けとは別の集合から解決する。
resolveFactLink :: FactState -> Text -> Either [RequestError] (Id 'KLink)
resolveFactLink = resolveAmong . factLinkIds


resolveObservation :: IngestionState -> Text -> Either [RequestError] ObservationId
resolveObservation = resolveAmong . observationIds


resolveImport :: IngestionState -> Text -> Either [RequestError] ImportId
resolveImport = resolveAmong . importIds


resolveReconciliation :: ReconciliationState -> Text -> Either [RequestError] ReconciliationId
resolveReconciliation = resolveAmong . reconciliationIds


resolveResource :: AssetState -> Text -> Either [RequestError] ResourceId
resolveResource = resolveAmong . resourceIds


resolveOffice :: OfficeState -> Text -> Either [RequestError] OfficeId
resolveOffice = resolveAmong . officeIds


resolveCounterparty :: CounterpartyState -> Text -> Either [RequestError] CounterpartyId
resolveCounterparty = resolveAmong . counterpartyIds


resolveContract :: ContractState -> Text -> Either [RequestError] ContractId
resolveContract = resolveAmong . contractIds


{- | 名称（前後の空白を除いて完全一致）が同じ有効な取引先。なければ 'Nothing'、複数あれば曖昧として拒否する。
無効化した取引先は新しい記録に使えないので候補にしない（MS4）。
-}
findCounterpartyByName :: CounterpartyState -> Text -> Either [RequestError] (Maybe CounterpartyId)
findCounterpartyByName state raw = case matches of
    [] -> Right Nothing
    [one] -> Right (Just one)
    many -> Left [AmbiguousCounterpartyName name (map (displayCounterpartyIn state) many)]
    where
        name = T.strip raw
        matches =
            [ counterpartyId c
            | c <- findAllCounterparties state
            , isActive c
            , T.strip (counterpartyName (counterpartyContent c)) == name
            ]


-- | 照合の対象：明細の観測情報（@OBS-@）または帳簿の仕訳明細（@JE-xxxxxxxx/n@）。
resolveStatementItem :: BookState -> Text -> Either [RequestError] (Either ObservationId LineId)
resolveStatementItem state text = case T.takeWhile (/= '-') text of
    "OBS" -> Left <$> resolveObservation (bookIngestion state) text
    "JE" -> Right <$> resolveLine (bookLedger state) text
    _ -> Left [WrongReferenceKind text]


resolveReport :: ReportState -> Text -> Either [RequestError] ReportId
resolveReport = resolveAmong . reportIds


resolveAssessment :: A.AssessmentState -> Text -> Either [RequestError] A.AssessmentId
resolveAssessment = resolveAmong . map A.assessmentId . A.allAssessments


resolveClose :: ClosingState -> Text -> Either [RequestError] CloseId
resolveClose = resolveAmong . closeIds


{- | 取込プロファイルの版。@名前\@版@ で指定し、版を省くと最新の版を使う。
過去の取込が使った版は変わらない（FR-IMP-007）。
-}
resolveProfile :: IngestionState -> Text -> Either [RequestError] ProfileRef
resolveProfile ingestion text = case T.breakOnEnd "@" (T.strip text) of
    ("", name) -> latest name
    (prefix, digits)
        | not (T.null digits) && T.all isDigit digits
        , Just n <- readMaybe (T.unpack digits) ->
            known (ProfileRef (T.dropEnd 1 prefix) n)
        | otherwise -> Left [MalformedReference text]
    where
        profiles = allProfiles ingestion
        known ref
            | ref `elem` profiles = Right ref
            | otherwise = Left [UnknownReference text]
        latest name = case [ref | ref@(ProfileRef other _) <- profiles, other == name] of
            [] -> Left [UnknownReference text]
            refs -> Right (maximum refs)


{- | @JE-xxxxxxxx/n@ の形の仕訳明細の参照。明細が実在するかはドメインが判断する。
失敗の報告には、利用者が入力した文字列全体を使う。
-}
resolveLine :: LedgerState -> Text -> Either [RequestError] LineId
resolveLine ledger text = case T.breakOn "/" text of
    (entryText, rest)
        | Just n <- lineNumber (T.drop 1 rest) ->
            first (map (renameReference text)) (LineId <$> resolveEntry ledger entryText <*> pure n)
    _ -> Left [MalformedReference text]
    where
        lineNumber digits
            | not (T.null digits) && T.all isDigit digits = readMaybe (T.unpack digits)
            | otherwise = Nothing


-- | 証憑の関連付けなどの対象。接頭辞で種類を決める。
resolveSubject :: BookState -> Text -> Either [RequestError] EntityRef
resolveSubject state text = case T.takeWhile (/= '-') text of
    "EVT" -> RefFact <$> resolveFact (bookFacts state) text
    "ASM" -> RefAssessment <$> resolveAssessment (bookAssessments state) text
    "DEC" -> RefDecision <$> resolveDecision (bookDecisions state) text
    "JE"
        | "/" `T.isInfixOf` text -> RefLine <$> resolveLine (bookLedger state) text
        | otherwise -> RefJournal <$> resolveEntry (bookLedger state) text
    _ -> Left [WrongReferenceKind text]


displayObservationIn :: IngestionState -> ObservationId -> Text
displayObservationIn = displayIdAmong . observationIds


displayImportIn :: IngestionState -> ImportId -> Text
displayImportIn = displayIdAmong . importIds


-- | 'resolveProfile' で解決できる @名前\@版@ の形。
displayProfile :: ProfileRef -> Text
displayProfile (ProfileRef name n) = name <> "@" <> T.show n


displayReconciliationIn :: ReconciliationState -> ReconciliationId -> Text
displayReconciliationIn = displayIdAmong . reconciliationIds


displayResourceIn :: AssetState -> ResourceId -> Text
displayResourceIn = displayIdAmong . resourceIds


displayOfficeIn :: OfficeState -> OfficeId -> Text
displayOfficeIn = displayIdAmong . officeIds


displayCounterpartyIn :: CounterpartyState -> CounterpartyId -> Text
displayCounterpartyIn = displayIdAmong . counterpartyIds


displayContractIn :: ContractState -> ContractId -> Text
displayContractIn = displayIdAmong . contractIds


displayCloseIn :: ClosingState -> CloseId -> Text
displayCloseIn = displayIdAmong . closeIds


displayReportIn :: ReportState -> ReportId -> Text
displayReportIn = displayIdAmong . reportIds


displayEntryIn :: LedgerState -> EntryId -> Text
displayEntryIn = displayIdAmong . entryIds


displayFactIn :: FactState -> FactId -> Text
displayFactIn = displayIdAmong . factIds


displayAssessmentIn :: A.AssessmentState -> A.AssessmentId -> Text
displayAssessmentIn = displayIdAmong . map A.assessmentId . A.allAssessments


displayDecisionIn :: DecisionState -> DecisionId -> Text
displayDecisionIn = displayIdAmong . decisionIds


displayEvidenceIn :: EvidenceState -> EvidenceId -> Text
displayEvidenceIn = displayIdAmong . evidenceIds


displayClearingIn :: ClearingState -> ClearingId -> Text
displayClearingIn = displayIdAmong . clearingIds


displayFactLinkIn :: FactState -> Id 'KLink -> Text
displayFactLinkIn = displayIdAmong . factLinkIds


displayEvidenceLinkIn :: EvidenceState -> LinkId -> Text
displayEvidenceLinkIn = displayIdAmong . evidenceLinkIds


displayWaiverIn :: EvidenceState -> LinkId -> Text
displayWaiverIn = displayIdAmong . waiverIds


-- | 'resolveLine' で解決できる @JE-xxxxxxxx/n@ の形。
displayLineIn :: LedgerState -> LineId -> Text
displayLineIn ledger (LineId entry n) = displayEntryIn ledger entry <> "/" <> T.show n


observationIds :: IngestionState -> [ObservationId]
observationIds = map observationId . allObservations


importIds :: IngestionState -> [ImportId]
importIds = map importId . allImports


reconciliationIds :: ReconciliationState -> [ReconciliationId]
reconciliationIds = map reconciliationId . allReconciliations


resourceIds :: AssetState -> [ResourceId]
resourceIds = map resourceId . allResources


officeIds :: OfficeState -> [OfficeId]
officeIds = map officeId . findAllOffices


counterpartyIds :: CounterpartyState -> [CounterpartyId]
counterpartyIds = map counterpartyId . findAllCounterparties


contractIds :: ContractState -> [ContractId]
contractIds = map contractId . findAllContracts


closeIds :: ClosingState -> [CloseId]
closeIds = map closeId . allCloses


reportIds :: ReportState -> [ReportId]
reportIds = map finalizedId . allReports


entryIds :: LedgerState -> [EntryId]
entryIds ledger = map entryId (findDraftEntries ledger <> findPostedEntries ledger)


factIds :: FactState -> [FactId]
factIds = map factId . allFacts


decisionIds :: DecisionState -> [DecisionId]
decisionIds = map decisionId . allDecisions


evidenceIds :: EvidenceState -> [EvidenceId]
evidenceIds = map evidenceId . findAllEvidence


clearingIds :: ClearingState -> [ClearingId]
clearingIds = map clearingId . findAllClearings


evidenceLinkIds :: EvidenceState -> [LinkId]
evidenceLinkIds = map linkId . findAllLinks


waiverIds :: EvidenceState -> [LinkId]
waiverIds = map waiverId . findAllWaivers


factLinkIds :: FactState -> [Id 'KLink]
factLinkIds = map factLinkId . allFactLinks


-- | 既知の識別子の中から一意に解決する。候補が複数あれば曖昧として拒否する。
resolveAmong :: HasPrefix k => [Id k] -> Text -> Either [RequestError] (Id k)
resolveAmong known text = case resolveId text known of
    Resolved i -> Right i
    Ambiguous candidates -> Left [AmbiguousReference text (map (displayIdAmong known) candidates)]
    NotFound -> Left [UnknownReference text]
    TooShort -> Left [TooShortReference text]
    WrongKind _ -> Left [WrongReferenceKind text]
    Malformed -> Left [MalformedReference text]


renameReference :: Text -> RequestError -> RequestError
renameReference text = \case
    UnknownReference _ -> UnknownReference text
    AmbiguousReference _ candidates -> AmbiguousReference text candidates
    WrongReferenceKind _ -> WrongReferenceKind text
    MalformedReference _ -> MalformedReference text
    TooShortReference _ -> TooShortReference text
    other -> other
