{-# LANGUAGE OrPatterns #-}

{- | 証憑（設計書 6.3, FR-EVD-*）。

集約は 3 つ：証憑そのもの（'Evidence'）、記録との関連付け（'EvidenceLink'）、証憑が存在しない理由の宣言（'EvidenceWaiver'）。
どれも消さず、状態の変化（置換・取下げ・関連付けの解除・宣言の取消）を理由とともに残す。

証憑は業務上の書類（種類と記載事項）と、取得したままの原本（'OriginalArtifact'、子エンティティ）を持つ。
原本は取得のときに一度だけ作り、置き換えない（訂正版は新しい証憑にする）。記載事項は、自動で抽出した値と
利用者が確認した値を分けて持ち、確認の訂正は新しい確認として前の確認を残す。
関連付けの対象が存在するかは他の集約を読む必要があるため、文脈から受け取る関数で判断する。
-}
module Domain.Evidence
    ( EvidenceId
    , LinkId
    , ContentHash
    , mkContentHash
    , hashContent
    , ArtifactId
    , DocumentKind (..)
    , AcquisitionMethod (..)
    , ScanColor (..)
    , ScanInfo (..)
    , Acquisition (..)
    , EvidenceInput (..)
    , EvidenceStatus (..)
    , OriginalArtifact
    , artifactId
    , artifactHash
    , artifactSize
    , artifactMediaType
    , artifactOriginalName
    , artifactAcquisition
    , DocumentFields (..)
    , TaxRateAmount (..)
    , noDocumentFields
    , FieldReading (..)
    , Evidence
    , evidenceId
    , originalArtifact
    , contentHash
    , evidenceKind
    , evidenceNote
    , evidenceCounterparty
    , evidenceStatus
    , extractedFields
    , fieldConfirmations
    , readField
    , LinkStatus (..)
    , EvidenceLink
    , linkId
    , linkSubject
    , linkedEvidence
    , linkStatus
    , linkNote
    , WaiverKind (..)
    , WaiverStatus (..)
    , EvidenceWaiver
    , waiverId
    , waiverSubject
    , waiverKind
    , waiverReason
    , waiverStatus
    , SubjectEvidenceStatus (..)
    , EvidenceState
    , emptyEvidenceState
    , findEvidence
    , findAllEvidence
    , findEvidenceByHash
    , findLink
    , findAllLinks
    , findWaiver
    , findAllWaivers
    , findLinksOf
    , deriveSubjectEvidenceStatus
    , deriveEvidenceRequirementStatus
    , FileStatus (..)
    , checkEvidence
    , activeEvidenceReferences
    , EvidenceContext (..)
    , EvidenceCommand (..)
    , EvidenceEvent (..)
    , EvidenceError (..)
    , decide
    , applyEvent
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.List (find, nub)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.LegalRule.Ref (LegalRuleRef (..), ReviewStatus (..), RuleId, RuleVersion)
import Domain.Master.Counterparty
    ( CounterpartyId
    , CounterpartyProblem
    , CounterpartyState
    , findCounterpartyProblem
    )
import Domain.Shared.Actor (Actor)
import Domain.Shared.Check (CheckResult)
import Domain.Shared.Digest (ContentHash, parseSha256, sha256)
import Domain.Shared.Id
import Domain.Shared.Money (Money)
import Domain.Shared.Reason
import Domain.Shared.Ref
import Domain.Shared.Validation

import Domain.Shared.Check qualified as Check


type EvidenceId = Id 'KEvidence


type LinkId = Id 'KLink


type ArtifactId = Id 'KArtifact


-- | 書類の業務上の種類（FR-EVD-001）。法令上の保存区分（6.20）とは別に持つ。
data DocumentKind
    = Invoice
    | Receipt
    | -- | 返品・値引き等の通知書（貸方）
      CreditNote
    | -- | 返品・値引き等の通知書（借方）
      DebitNote
    | DeliveryNote
    | Contract
    | PurchaseOrder
    | BankStatement
    | CardStatement
    | PaymentNotice
    | OtherBusinessDocument Text
    deriving stock (Data, Eq, Generic, Show)


-- | 原本の取得経路（FR-EVD-001）。保存区分の判定の入力になる。拡張子やメディアタイプからは決めない。
data AcquisitionMethod
    = ElectronicTransaction
    | EmailAttachment
    | EmailBody
    | WebDownload
    | EInvoice
    | PaperOriginal
    | ScannedPaper
    | ManualImport
    | ExternalSystemImport
    | OtherAcquisition Text
    deriving stock (Data, Eq, Generic, Show)


-- | スキャンの色調（スキャナ保存の評価、設計書 6.20.9）。
data ScanColor = ColorScan | GrayscaleScan
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 紙の原本をスキャンしたときの読み取りの事実（FR-SCN-001）。

スキャンの日時・入力者は 'Acquisition' の取得日時・取得者が持ち、ここには読み取りの条件だけを持つ。
分からない項目は 'Nothing' とし、評価では要確認にする（満たしたことにはしない）。
令和 6 年 1 月 1 日以後は解像度・階調・大きさに関する情報の保存自体は要件でないが、
読み取りの基準（解像度・階調）を評価するために記録できるようにする。
-}
data ScanInfo = ScanInfo {
    scanResolutionDpi :: Maybe Int
    , scanGradationLevels :: Maybe Int
    -- ^ 赤・緑・青（一般書類は白から黒まで）の階調数
    , scanColor :: Maybe ScanColor
    , scanDocumentSize :: Maybe Text
    -- ^ 紙の原本の大きさ（例：A4）
    , scanDevice :: Maybe Text
    -- ^ スキャンの方法・機器（例：複合機、スマートフォン）
    }
    deriving stock (Data, Eq, Generic, Show)


data Acquisition = Acquisition {
    acquisitionMethod :: AcquisitionMethod
    , acquiredAt :: UTCTime
    , acquiredBy :: Actor
    , acquisitionSource :: Maybe Text
    -- ^ 取得元（送信者・URL など）
    , acquisitionScan :: Maybe ScanInfo
    -- ^ スキャンした原本の読み取りの事実（'ScannedPaper' のときだけ）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 取得した原本。ハッシュ・大きさ・種類は Infrastructure がファイルから求めて渡す。
data EvidenceInput = EvidenceInput {
    eiArtifact :: ArtifactId
    , eiHash :: ContentHash
    , eiSize :: Integer
    , eiMediaType :: Text
    , eiOriginalName :: Text
    , eiAcquisition :: Acquisition
    , eiKind :: DocumentKind
    , eiNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 取得したままの原本（子エンティティ）。構成子は公開せず、証憑の取得でだけ作る。
data OriginalArtifact = OriginalArtifact {
    storedArtifactId :: ArtifactId
    , storedArtifactHash :: ContentHash
    , storedArtifactSize :: Integer
    , storedArtifactMediaType :: Text
    , storedArtifactOriginalName :: Text
    -- ^ 取得時のファイル名。識別子にしない
    , storedArtifactAcquisition :: Acquisition
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 書類の記載事項（FR-EVD-010）。記載のないものは 'Nothing'。
data DocumentFields = DocumentFields {
    dfTransactionDate :: Maybe Day
    , dfIssueDate :: Maybe Day
    , dfAmount :: Maybe Money
    , dfCounterpartyName :: Maybe Text
    , dfIssuer :: Maybe Text
    , dfRecipient :: Maybe Text
    , dfRegistrationNumber :: Maybe Text
    -- ^ 適格請求書発行事業者の登録番号（記載のまま）
    , dfContent :: Maybe Text
    -- ^ 取引内容（適格請求書の記載事項、FR-TAX-011）
    , dfTaxBreakdown :: Maybe [TaxRateAmount]
    -- ^ 税率ごとの対価の額と消費税額等（同上）
    }
    deriving stock (Data, Eq, Generic, Show)


noDocumentFields :: DocumentFields
noDocumentFields = DocumentFields Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing


-- | 税率ごとの対価の額（税抜）と消費税額等（FR-TAX-011）。
data TaxRateAmount = TaxRateAmount {
    traRate :: Rational
    , traTaxableAmount :: Money
    , traTaxAmount :: Money
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 記載事項の一項目の読み。利用者が確認していない抽出値を、確認済みとして扱わない。
data FieldReading a = ConfirmedValue a | UnconfirmedValue a | NotRecorded
    deriving stock (Eq, Show)


data EvidenceStatus = Current | Superseded EvidenceId Reason | Withdrawn Reason
    deriving stock (Data, Eq, Generic, Show)


data Evidence = Evidence {
    storedEvidenceId :: EvidenceId
    , storedKind :: DocumentKind
    , storedNote :: Maybe Text
    , storedCounterparty :: Maybe CounterpartyId
    -- ^ 取引先マスタへの参照。書類の原文（'dfCounterpartyName'）とは別（FR-MST-004）
    , storedArtifact :: OriginalArtifact
    , storedExtracted :: Maybe DocumentFields
    , storedConfirmations :: [DocumentFields]
    -- ^ 新しい確認が先頭
    , storedEvidenceStatus :: EvidenceStatus
    }
    deriving stock (Data, Eq, Generic, Show)


data LinkStatus = Linked | Unlinked Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceLink = EvidenceLink {
    storedLinkId :: LinkId
    , storedLinkSubject :: EntityRef
    , storedLinkedEvidence :: EvidenceId
    , storedLinkStatus :: LinkStatus
    , storedLinkNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 証憑が存在しない理由（FR-EVD-007）。どれも保存義務を終わらせない（E7）。
data WaiverKind
    = NotRequired
    | Unobtainable
    | NotYetObtained
    | Lost
    | -- | 法令上の例外を適用した（帳簿が採用した規則と版。下書きは不可）
      LegalExceptionApplied LegalRuleRef
    deriving stock (Data, Eq, Generic, Show)


data WaiverStatus = InEffect | Revoked Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceWaiver = EvidenceWaiver {
    storedWaiverId :: LinkId
    , storedWaiverSubject :: EntityRef
    , storedWaiverKind :: WaiverKind
    , storedWaiverReason :: Reason
    , storedWaiverStatus :: WaiverStatus
    }
    deriving stock (Data, Eq, Generic, Show)


evidenceId :: Evidence -> EvidenceId
evidenceId = storedEvidenceId


originalArtifact :: Evidence -> OriginalArtifact
originalArtifact = storedArtifact


contentHash :: Evidence -> ContentHash
contentHash = artifactHash . storedArtifact


evidenceKind :: Evidence -> DocumentKind
evidenceKind = storedKind


evidenceNote :: Evidence -> Maybe Text
evidenceNote = storedNote


evidenceCounterparty :: Evidence -> Maybe CounterpartyId
evidenceCounterparty = storedCounterparty


extractedFields :: Evidence -> Maybe DocumentFields
extractedFields = storedExtracted


-- | 利用者の確認の履歴（新しいものが先頭）。訂正しても前の確認は残る（E6）。
fieldConfirmations :: Evidence -> [DocumentFields]
fieldConfirmations = storedConfirmations


-- | 一項目の読み。確認があれば最新の確認だけを見る（確認で空にした項目に抽出値を持ち出さない）。
readField :: (DocumentFields -> Maybe a) -> Evidence -> FieldReading a
readField field e = case storedConfirmations e of
    latest : _ -> maybe NotRecorded ConfirmedValue (field latest)
    [] -> maybe NotRecorded UnconfirmedValue (storedExtracted e >>= field)


artifactId :: OriginalArtifact -> ArtifactId
artifactId = storedArtifactId


artifactHash :: OriginalArtifact -> ContentHash
artifactHash = storedArtifactHash


artifactSize :: OriginalArtifact -> Integer
artifactSize = storedArtifactSize


artifactMediaType :: OriginalArtifact -> Text
artifactMediaType = storedArtifactMediaType


artifactOriginalName :: OriginalArtifact -> Text
artifactOriginalName = storedArtifactOriginalName


artifactAcquisition :: OriginalArtifact -> Acquisition
artifactAcquisition = storedArtifactAcquisition


evidenceStatus :: Evidence -> EvidenceStatus
evidenceStatus = storedEvidenceStatus


linkId :: EvidenceLink -> LinkId
linkId = storedLinkId


linkSubject :: EvidenceLink -> EntityRef
linkSubject = storedLinkSubject


linkedEvidence :: EvidenceLink -> EvidenceId
linkedEvidence = storedLinkedEvidence


linkStatus :: EvidenceLink -> LinkStatus
linkStatus = storedLinkStatus


linkNote :: EvidenceLink -> Maybe Text
linkNote = storedLinkNote


waiverId :: EvidenceWaiver -> LinkId
waiverId = storedWaiverId


waiverSubject :: EvidenceWaiver -> EntityRef
waiverSubject = storedWaiverSubject


waiverKind :: EvidenceWaiver -> WaiverKind
waiverKind = storedWaiverKind


waiverReason :: EvidenceWaiver -> Reason
waiverReason = storedWaiverReason


waiverStatus :: EvidenceWaiver -> WaiverStatus
waiverStatus = storedWaiverStatus


-- | ある記録の証憑の充足状態（FR-EVD-007）。未登録（NoEvidence）と、宣言済みの不要・取得不能を区別する。
data SubjectEvidenceStatus
    = Evidenced [EvidenceId]
    | Waived WaiverKind Reason
    | NoEvidence
    | EvidenceNotApplicable
    deriving stock (Data, Eq, Generic, Show)


data EvidenceState = EvidenceState {
    evidences :: Map EvidenceId Evidence
    , links :: Map LinkId EvidenceLink
    , waivers :: Map LinkId EvidenceWaiver
    }
    deriving stock (Data, Eq, Generic, Show)


data EvidenceContext = EvidenceContext {
    subjectExists :: EntityRef -> Bool
    , adoptedRuleRef :: RuleId -> RuleVersion -> Maybe LegalRuleRef
    -- ^ 帳簿が採用した規則の版（6.19.1）
    , evidenceCounterparties :: CounterpartyState
    -- ^ 証憑の取引先の参照先（MS4）
    }


data EvidenceCommand
    = AcquireEvidence EvidenceId EvidenceInput
    | -- | 自動で抽出した記載事項
      RecordDocumentFields EvidenceId DocumentFields
    | -- | 利用者が確認した記載事項
      ConfirmDocumentFields EvidenceId DocumentFields
    | -- | 旧証憑、新証憑、理由
      SupersedeEvidence EvidenceId EvidenceId Reason
    | WithdrawEvidence EvidenceId Reason
    | LinkEvidence LinkId EntityRef EvidenceId
    | LinkEvidenceWithNote LinkId EntityRef EvidenceId Text
    | UnlinkEvidence LinkId Reason
    | WaiveEvidence LinkId EntityRef WaiverKind Reason
    | RevokeWaiver LinkId Reason
    | -- | 取引先マスタへの関連付けの変更（外すときは 'Nothing'）
      ChangeEvidenceCounterparty EvidenceId (Maybe CounterpartyId) Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceEvent
    = EvidenceAcquired Evidence
    | DocumentFieldsExtracted EvidenceId DocumentFields
    | DocumentFieldsConfirmed EvidenceId DocumentFields
    | EvidenceSuperseded EvidenceId EvidenceId Reason
    | EvidenceWithdrawn EvidenceId Reason
    | EvidenceLinked EvidenceLink
    | EvidenceUnlinked LinkId Reason
    | EvidenceWaived EvidenceWaiver
    | EvidenceWaiverRevoked LinkId Reason
    | EvidenceCounterpartyChanged EvidenceId (Maybe CounterpartyId) Reason
    deriving stock (Data, Eq, Generic, Show)


data EvidenceError
    = InvalidContentHash Text
    | DuplicateEvidenceId EvidenceId
    | DuplicateEvidence EvidenceId
    | DuplicateArtifactId ArtifactId
    | EmptyOriginalName
    | NegativeSize
    | EmptyDocumentKind
    | EmptyAcquisitionMethod
    | -- | スキャン情報が取得経路と合わない、又は解像度・階調が正でない（FR-SCN-001）
      InvalidScanInfo
    | EmptyDocumentFields
    | EvidenceNotFound EvidenceId
    | NotCurrent EvidenceId
    | SameEvidence EvidenceId
    | DuplicateLinkId LinkId
    | SubjectNotFound EntityRef
    | InvalidSubject EntityRef
    | AlreadyLinked LinkId
    | LinkNotFound LinkId
    | AlreadyUnlinked LinkId
    | AlreadyWaived LinkId
    | SubjectAlreadyEvidenced EntityRef
    | WaiverNotFound LinkId
    | AlreadyRevoked LinkId
    | -- | 帳簿が採用していない規則の版（確認状態が採用したものと違う場合も含む）
      UnadoptedLegalRule LegalRuleRef
    | DraftLegalRule LegalRuleRef
    | -- | 新しく関連付ける取引先が使えない（MS4）
      EvidenceCounterpartyUnavailable CounterpartyId CounterpartyProblem
    | EvidenceCounterpartyUnchanged EvidenceId
    deriving stock (Data, Eq, Generic, Show)


mkContentHash :: Text -> Either EvidenceError ContentHash
mkContentHash raw = maybe (Left (InvalidContentHash raw)) Right (parseSha256 raw)


emptyEvidenceState :: EvidenceState
emptyEvidenceState = EvidenceState Map.empty Map.empty Map.empty


findEvidence :: EvidenceId -> EvidenceState -> Maybe Evidence
findEvidence i = Map.lookup i . evidences


findAllEvidence :: EvidenceState -> [Evidence]
findAllEvidence = Map.elems . evidences


-- | 原本の SHA-256。
hashContent :: ByteString -> ContentHash
hashContent = sha256


findEvidenceByHash :: ContentHash -> EvidenceState -> Maybe Evidence
findEvidenceByHash hash = find ((== hash) . contentHash) . Map.elems . evidences


findLink :: LinkId -> EvidenceState -> Maybe EvidenceLink
findLink i = Map.lookup i . links


-- | 解除された関連付けも含むすべての関連付け。
findAllLinks :: EvidenceState -> [EvidenceLink]
findAllLinks = Map.elems . links


findLinksOf :: EntityRef -> EvidenceState -> [EvidenceLink]
findLinksOf subject = filter isLinked . Map.elems . links
    where
        isLinked link = linkSubject link == subject && linkStatus link == Linked


findWaiver :: LinkId -> EvidenceState -> Maybe EvidenceWaiver
findWaiver i = Map.lookup i . waivers


-- | 撤回された宣言も含むすべての証憑不要・取得不能の宣言。
findAllWaivers :: EvidenceState -> [EvidenceWaiver]
findAllWaivers = Map.elems . waivers


findActiveWaiver :: EntityRef -> EvidenceState -> Maybe EvidenceWaiver
findActiveWaiver subject = find isActive . Map.elems . waivers
    where
        isActive waiver = waiverSubject waiver == subject && waiverStatus waiver == InEffect


activeEvidenceReferences :: EvidenceState -> [[EntityRef]]
activeEvidenceReferences state =
    [ [linkSubject link, RefEvidence (linkedEvidence link)]
    | link <- Map.elems (links state)
    , linkStatus link == Linked
    ]
        <> [[waiverSubject waiver] | waiver <- Map.elems (waivers state), waiverStatus waiver == InEffect]
        <> [ [RefEvidence (evidenceId e), RefEvidence related]
           | e <- Map.elems (evidences state)
           , Superseded related _ <- [evidenceStatus e]
           ]


deriveSubjectEvidenceStatus :: EntityRef -> EvidenceState -> SubjectEvidenceStatus
deriveSubjectEvidenceStatus subject state =
    case filter isCurrent (map linkedEvidence (findLinksOf subject state)) of
        [] -> maybe NoEvidence (\w -> Waived (waiverKind w) (waiverReason w)) (findActiveWaiver subject state)
        current -> Evidenced current
    where
        isCurrent i = (evidenceStatus <$> findEvidence i state) == Just Current


deriveEvidenceRequirementStatus :: Bool -> EntityRef -> EvidenceState -> SubjectEvidenceStatus
deriveEvidenceRequirementStatus required subject state = case deriveSubjectEvidenceStatus subject state of
    NoEvidence | not required -> EvidenceNotApplicable
    status -> status


data FileStatus = Intact | Missing | Altered ContentHash | Redacted | NotHashed
    deriving stock (Data, Eq, Generic, Show)


checkEvidence :: Map EvidenceId FileStatus -> [EntityRef] -> EvidenceState -> [CheckResult]
checkEvidence files required state =
    [ checkFiles "CHK-EVD-01" Check.Error (\case Altered _ -> True; _ -> False)
    , checkFiles "CHK-EVD-02" Check.Warning (== Missing)
    , if null required
        then Check.notApplicable "CHK-EVD-03"
        else
            Check.mkCheckResult
                "CHK-EVD-03"
                Check.Warning
                [ Check.Finding [subject]
                | subject <- nub required
                , deriveSubjectEvidenceStatus subject state == NoEvidence
                ]
    , case fileFindings (\status -> status == NotHashed || status == Redacted) of
        [] -> Check.notApplicable "CHK-EVD-04"
        findings -> Check.mkCheckResult "CHK-EVD-04" Check.NotChecked findings
    ]
    where
        fileFindings predicate =
            [ Check.Finding [RefEvidence i]
            | i <- Map.keys (evidences state)
            , predicate (Map.findWithDefault NotHashed i files)
            ]
        checkFiles i severity predicate
            | Map.null (evidences state) = Check.notApplicable i
            | otherwise = Check.mkCheckResult i severity (fileFindings predicate)


decide
    :: EvidenceContext -> EvidenceCommand -> EvidenceState -> Either [EvidenceError] [EvidenceEvent]
decide ctx command state = fmap (: []) . toEither $ case command of
    AcquireEvidence i input -> acquireEvidence state i input
    RecordDocumentFields i fields -> DocumentFieldsExtracted i fields <$ validateFields state i fields
    ConfirmDocumentFields i fields -> DocumentFieldsConfirmed i fields <$ validateFields state i fields
    SupersedeEvidence old new reason ->
        EvidenceSuperseded old new reason
            <$ (check (old /= new) (SameEvidence old) *> validateCurrent state old *> validateCurrent state new)
    WithdrawEvidence i reason -> EvidenceWithdrawn i reason <$ validateCurrent state i
    LinkEvidence i subject e -> linkEvidence ctx state i subject e Nothing
    LinkEvidenceWithNote i subject e note -> linkEvidence ctx state i subject e (Just note)
    UnlinkEvidence i reason -> unlinkEvidence state i reason
    WaiveEvidence i subject kind reason -> waiveEvidence ctx state i subject kind reason
    RevokeWaiver i reason -> revokeWaiver state i reason
    ChangeEvidenceCounterparty i c r -> case findEvidence i state of
        Nothing -> failure [EvidenceNotFound i]
        Just e ->
            EvidenceCounterpartyChanged i c r <$ (validateChanged *> validateCounterparty)
            where
                validateChanged = check (evidenceCounterparty e /= c) (EvidenceCounterpartyUnchanged i)
                validateCounterparty = case c of
                    Just x
                        | Just p <- findCounterpartyProblem x (evidenceCounterparties ctx) ->
                            failure [EvidenceCounterpartyUnavailable x p]
                    _ -> ok ()


acquireEvidence
    :: EvidenceState -> EvidenceId -> EvidenceInput -> Validation [EvidenceError] EvidenceEvent
acquireEvidence state i input =
    EvidenceAcquired
        ( Evidence {
            storedEvidenceId = i
            , storedKind = eiKind input
            , storedNote = eiNote input
            , storedCounterparty = Nothing
            , storedArtifact =
                OriginalArtifact {
                    storedArtifactId = eiArtifact input
                    , storedArtifactHash = eiHash input
                    , storedArtifactSize = eiSize input
                    , storedArtifactMediaType = eiMediaType input
                    , storedArtifactOriginalName = eiOriginalName input
                    , storedArtifactAcquisition = eiAcquisition input
                    }
            , storedExtracted = Nothing
            , storedConfirmations = []
            , storedEvidenceStatus = Current
            }
        )
        <$ ( check (isNothing (findEvidence i state)) (DuplicateEvidenceId i)
                *> traverse_
                    (failure . pure . DuplicateEvidence . evidenceId)
                    (findEvidenceByHash (eiHash input) state)
                *> check
                    (eiArtifact input `notElem` map (artifactId . storedArtifact) (Map.elems (evidences state)))
                    (DuplicateArtifactId (eiArtifact input))
                *> check (named (eiOriginalName input)) EmptyOriginalName
                *> check (eiSize input >= 0) NegativeSize
                *> check (case eiKind input of OtherBusinessDocument k -> named k; _ -> True) EmptyDocumentKind
                *> check
                    (case acquisitionMethod (eiAcquisition input) of OtherAcquisition m -> named m; _ -> True)
                    EmptyAcquisitionMethod
                *> check (validScan (eiAcquisition input)) InvalidScanInfo
           )
    where
        named = not . T.null . T.strip


-- | スキャン情報はスキャンした原本にだけ付け、解像度・階調は分かれば正の値にする。
validScan :: Acquisition -> Bool
validScan acquisition = case acquisitionScan acquisition of
    Nothing -> True
    Just scan ->
        acquisitionMethod acquisition == ScannedPaper
            && all (> 0) (scanResolutionDpi scan)
            && all (> 0) (scanGradationLevels scan)
            && all named (scanDocumentSize scan)
            && all named (scanDevice scan)
    where
        named = not . T.null . T.strip


-- | 記載事項は、存在する証憑について、何か一つは書いてあるときだけ記録する（取下げ・置換の後も記録できる）。
validateFields :: EvidenceState -> EvidenceId -> DocumentFields -> Validation [EvidenceError] ()
validateFields state i fields =
    check (Map.member i (evidences state)) (EvidenceNotFound i)
        *> check (fields /= noDocumentFields) EmptyDocumentFields


validateCurrent :: EvidenceState -> EvidenceId -> Validation [EvidenceError] ()
validateCurrent state i = case findEvidence i state of
    Nothing -> failure [EvidenceNotFound i]
    Just evidence -> check (evidenceStatus evidence == Current) (NotCurrent i)


validateSubject :: EvidenceContext -> EntityRef -> Validation [EvidenceError] ()
validateSubject ctx subject
    | allowed = check (subjectExists ctx subject) (SubjectNotFound subject)
    | otherwise = failure [InvalidSubject subject]
    where
        allowed = case subject of
            RefAssessment _ -> True
            RefFact _ -> True
            RefDecision _ -> True
            RefJournal _ -> True
            RefLine _ -> True
            RefReconciliation _ -> True
            RefResource _ -> True
            _ -> False


validateLinkId :: EvidenceState -> LinkId -> Validation [EvidenceError] ()
validateLinkId state i =
    check (Map.notMember i (links state) && Map.notMember i (waivers state)) (DuplicateLinkId i)


linkEvidence
    :: EvidenceContext
    -> EvidenceState
    -> LinkId
    -> EntityRef
    -> EvidenceId
    -> Maybe Text
    -> Validation [EvidenceError] EvidenceEvent
linkEvidence ctx state i subject e note =
    EvidenceLinked (EvidenceLink i subject e Linked note)
        <$ ( validateLinkId state i
                *> validateSubject ctx subject
                *> validateCurrent state e
                *> traverse_ (failure . pure . AlreadyLinked . linkId) existing
           )
    where
        existing = find ((== e) . linkedEvidence) (findLinksOf subject state)


unlinkEvidence :: EvidenceState -> LinkId -> Reason -> Validation [EvidenceError] EvidenceEvent
unlinkEvidence state i reason = case findLink i state of
    Nothing -> failure [LinkNotFound i]
    Just link -> EvidenceUnlinked i reason <$ check (linkStatus link == Linked) (AlreadyUnlinked i)


waiveEvidence
    :: EvidenceContext
    -> EvidenceState
    -> LinkId
    -> EntityRef
    -> WaiverKind
    -> Reason
    -> Validation [EvidenceError] EvidenceEvent
waiveEvidence ctx state i subject kind reason =
    EvidenceWaived (EvidenceWaiver i subject kind reason InEffect)
        <$ ( validateLinkId state i
                *> validateSubject ctx subject
                *> traverse_ (failure . pure . AlreadyWaived . waiverId) (findActiveWaiver subject state)
                *> check noEvidence (SubjectAlreadyEvidenced subject)
                *> validateWaiverKind ctx kind
           )
    where
        noEvidence = case deriveSubjectEvidenceStatus subject state of
            Evidenced _ -> False
            _ -> True


-- | 法令上の例外は、帳簿が採用した確認済みの規則の版だけを根拠にできる（FR-RUL-003, FR-RUL-005）。
validateWaiverKind :: EvidenceContext -> WaiverKind -> Validation [EvidenceError] ()
validateWaiverKind ctx = \case
    LegalExceptionApplied ref@(LegalRuleRef i v status)
        | adoptedRuleRef ctx i v /= Just ref -> failure [UnadoptedLegalRule ref]
        | status == Draft -> failure [DraftLegalRule ref]
    _ -> ok ()


revokeWaiver :: EvidenceState -> LinkId -> Reason -> Validation [EvidenceError] EvidenceEvent
revokeWaiver state i reason = case findWaiver i state of
    Nothing -> failure [WaiverNotFound i]
    Just waiver -> EvidenceWaiverRevoked i reason <$ check (waiverStatus waiver == InEffect) (AlreadyRevoked i)


applyEvent :: EvidenceState -> EvidenceEvent -> EvidenceState
applyEvent state = \case
    EvidenceAcquired e -> state {evidences = Map.insert (evidenceId e) e (evidences state)}
    DocumentFieldsExtracted i fields -> onEvidence i \e -> e {storedExtracted = Just fields}
    DocumentFieldsConfirmed i fields -> onEvidence i \e -> e {storedConfirmations = fields : storedConfirmations e}
    EvidenceSuperseded old new reason -> setEvidenceStatus old (Superseded new reason)
    EvidenceWithdrawn i reason -> setEvidenceStatus i (Withdrawn reason)
    EvidenceLinked link -> state {links = Map.insert (linkId link) link (links state)}
    EvidenceUnlinked i reason -> state {links = Map.adjust (\link -> link {storedLinkStatus = Unlinked reason}) i (links state)}
    EvidenceWaived waiver -> state {waivers = Map.insert (waiverId waiver) waiver (waivers state)}
    EvidenceCounterpartyChanged i c _ -> onEvidence i \e -> e {storedCounterparty = c}
    EvidenceWaiverRevoked i reason ->
        state {
            waivers = Map.adjust (\waiver -> waiver {storedWaiverStatus = Revoked reason}) i (waivers state)
            }
    where
        setEvidenceStatus i status = onEvidence i \e -> e {storedEvidenceStatus = status}
        onEvidence i f = state {evidences = Map.adjust f i (evidences state)}
