{- | 複数のユースケースが共有する入力の詰め替え：経済的事実の内容・仕訳明細・会計判断・消込の内容・証憑のファイル・耐用年数の見積り・締めの承認・拠点の内容（Port）。

利用者が入力する形（科目コード・短縮 ID・整数の金額）を、ドメインの入力に詰め替える。
問題は集めて返し、ドメインの検証（判断の可否・仕訳の貸借など）は行わない。
-}
module Application.Port.Resolve.Input
    ( FactContentRequest (..)
    , resolveFactContent
    , LineRequest (..)
    , resolveLineInput
    , OutcomeRequest (..)
    , AmendsRequest (..)
    , ChangeRequest (..)
    , DecisionRequest (..)
    , PeriodEffectRequest (..)
    , resolveDecisionInput
    , AnswerRequest (..)
    , MeasureRequest (..)
    , AssessmentContentRequest (..)
    , AssessmentRequest (..)
    , resolveAssessmentInput
    , JournalRequest (..)
    , toJournalTarget
    , AllocationRequest (..)
    , ClearingRequest (..)
    , resolveClearingInput
    , EvidenceFileRequest (..)
    , resolveEvidenceInput
    , EstimateRequest (..)
    , toEstimateInput
    , AckRequest (..)
    , resolveAck
    , OfficeRequest (..)
    , toOfficeInput
    , CounterpartyRequest (..)
    , resolveCounterpartyInput
    , TemplateLineRequest (..)
    , JournalTemplateRequest (..)
    , resolveJournalTemplateInput
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference
    ( resolveAssessment
    , resolveCounterparty
    , resolveEntry
    , resolveLine
    , resolveResource
    , resolveSubject
    )
import Application.Port.Resolve.Value
    ( resolveAccount
    , resolveAmount
    , resolveContentHash
    , resolveReason
    , resolveSubaccount
    )
import Domain.Assessment
    ( Answer (..)
    , AssessmentInput (..)
    , ContentInput (..)
    , ErrorConclusion
    , Materiality
    , Measure (..)
    , QualitativeFactor
    )
import Domain.Asset (EstimateInput (..))
import Domain.Book
    ( BookState
    , bookAssessments
    , bookAssets
    , bookChart
    , bookCounterparties
    , bookLedger
    )
import Domain.Book.Account (Side)
import Domain.Clearing (AllocationInput (..), ClearingInput (..))
import Domain.Closing (Ack (..))
import Domain.Decision
    ( Amends (..)
    , DecisionInput (..)
    , DecisionKind
    , JournalTarget (..)
    , Outcome (..)
    , PeriodEffect (..)
    )
import Domain.Evidence
    ( Acquisition (..)
    , AcquisitionMethod
    , ArtifactId
    , DocumentKind
    , EvidenceInput (..)
    , ScanInfo
    )
import Domain.Fact (FactContent (..), FactDates, FactKind, KnowledgeInput)
import Domain.Ledger.Journal
    ( EntryId
    , EntryKind (..)
    , LedgerState
    , LineInput (..)
    , correctionGroup
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty
    ( CounterpartyInput (..)
    , CounterpartyRole
    , mkInvoiceRegistrationNumber
    )
import Domain.Master.JournalTemplate (JournalTemplateInput (..), TemplateLine (..))
import Domain.Master.Office (OfficeAddress (..), OfficeInput (..))
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Policy (StandardRef, Treatment)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id (PolicyRef (..), mkPolicyId)
import Domain.Shared.Money (Currency (..), Money (..), toMoney)


-- | 経済的事実の内容。金額は機能通貨の正の整数で、取引の向きは種類で表す。
data FactContentRequest = FactContentRequest {
    fcKind :: FactKind
    , fcDates :: FactDates
    , fcDescription :: Text
    , fcCounterparty :: Maybe Text
    -- ^ 取引先の短縮 ID（@CP-@）
    , fcAmount :: Integer
    , fcItems :: [Text]
    , fcContract :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveFactContent :: BookState -> FactContentRequest -> Resolving FactContent
resolveFactContent state request =
    ( \money party ->
        FactContent {
            kind = fcKind request
            , dates = fcDates request
            , description = fcDescription request
            , counterparty = party
            , amount = toMoney money
            , items = fcItems request
            , contract = fcContract request
            }
    )
        <$> resolved (resolveAmount (fcAmount request))
        <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (fcCounterparty request)


-- | 仕訳明細。科目はコードで、資源（固定資産）は短縮 ID（@AST-@）で指定する。
data LineRequest = LineRequest {
    lrAccount :: Text
    , lrSide :: Side
    , lrAmount :: Integer
    , lrCounterparty :: Maybe Text
    -- ^ 取引先の短縮 ID（@CP-@）
    , lrDueDate :: Maybe Day
    , lrMemo :: Maybe Text
    , lrResource :: Maybe Text
    -- ^ 資産計上・償却・処分の明細が対象とする資源
    , lrSubaccount :: Maybe Text
    -- ^ 補助科目。勘定科目の中のコードで指定する
    }
    deriving stock (Eq, Show)


resolveLineInput :: BookState -> LineRequest -> Resolving LineInput
resolveLineInput state request =
    ( \(account, subaccount) money party resource ->
        LineInput {
            liAccount = account
            , liSubaccount = subaccount
            , liSide = lrSide request
            , liAmount = money
            , liCounterparty = party
            , liDueDate = lrDueDate request
            , liMemo = lrMemo request
            , liResource = resource
            , liTags = emptyLineTags
            }
    )
        <$> resolved accountOf
        <*> resolved (resolveAmount (lrAmount request))
        <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (lrCounterparty request)
        <*> traverse (resolved . resolveResource (bookAssets state)) (lrResource request)
    where
        chart = bookChart state
        accountOf = do
            account <- resolveAccount chart (lrAccount request)
            (account,) <$> traverse (resolveSubaccount chart account (lrAccount request)) (lrSubaccount request)


data OutcomeRequest
    = PostLines (NonEmpty LineRequest)
    | -- | 確定仕訳を訂正・差額修正する明細（6.17.6）
      AmendLines AmendsRequest (NonEmpty LineRequest)
    | NoPostingBecause (Maybe Text)
    deriving stock (Eq, Show)


-- | 訂正の方式と、対象の仕訳（@JE-@）。
data AmendsRequest = CorrectEntry Text | AdjustEntry Text
    deriving stock (Eq, Show)


-- | 会計上の変更区分。方針は識別子と版、誤謬の評価は短縮 ID（@ASM-@）で指定する。
data ChangeRequest
    = ChangePolicy Text Integer
    | ChangeEstimate
    | ChangePresentation
    | ChangeErrorCorrection (NonEmpty Text)
    | ChangeNone
    deriving stock (Eq, Show)


{- | 会計判断の内容。対象は短縮 ID（@EVT-@・@DEC-@・@JE-@）で指定する。
理由を省略したときに既定の理由を使えるかは、ドメインが方針から判断する。
-}
data DecisionRequest = DecisionRequest {
    drSubjects :: NonEmpty Text
    , drKind :: DecisionKind
    , drTreatment :: Treatment
    , drOutcome :: OutcomeRequest
    , drReason :: Maybe Text
    , drBasisFacts :: [(Text, Text)]
    , drEffectiveOn :: Day
    , drManual :: Bool
    , drChange :: Maybe ChangeRequest
    , drPeriodEffects :: [PeriodEffectRequest]
    -- ^ 遡及処理の期間別影響額（6.17.8）。誤謬の訂正か方針の変更にだけ付ける。
    , drImpracticable :: Maybe (Text, Text)
    -- ^ これより前は実務上算定できない年度と、その理由。
    }
    deriving stock (Eq, Show)


-- | 期間別影響額：年度の ID・科目コード・その年度内の増減（借方を正、円）。
data PeriodEffectRequest = PeriodEffectRequest {
    perYear :: Text
    , perAccount :: Text
    , perAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 判断者と判断日は、リクエストではなく実行の文脈から与える。
resolveDecisionInput :: BookState -> Actor -> Day -> DecisionRequest -> Resolving DecisionInput
resolveDecisionInput state actor decidedOn request =
    ( \subjects outcome reason change effects impracticable ->
        DecisionInput {
            inputSubjects = subjects
            , inputKind = drKind request
            , inputTreatment = drTreatment request
            , inputOutcome = outcome
            , inputReason = reason
            , inputBasisFacts = drBasisFacts request
            , inputEstimates = []
            , inputCalculation = Nothing
            , inputActor = actor
            , inputDecidedOn = decidedOn
            , inputEffectiveOn = drEffectiveOn request
            , inputManual = drManual request
            , inputChange = change
            , inputPeriodEffects = effects
            , inputImpracticable = impracticable
            }
    )
        <$> traverse (resolved . resolveSubject state) (drSubjects request)
        <*> outcomeOf (drOutcome request)
        <*> traverse (resolved . resolveReason "reason") (drReason request)
        <*> traverse changeOf (drChange request)
        <*> traverse effectOf (drPeriodEffects request)
        <*> traverse
            (\(year, why) -> (FiscalYearId year,) <$> resolved (resolveReason "impracticable" why))
            (drImpracticable request)
    where
        effectOf e =
            (\account -> PeriodEffect (FiscalYearId (perYear e)) account (Money JPY (perAmount e)) Nothing)
                <$> resolved (resolveAccount (bookChart state) (perAccount e))
        outcomeOf = \case
            PostLines ls -> (`Postings` Nothing) <$> traverse (resolveLineInput state) ls
            AmendLines how ls -> flip Postings . Just <$> amendsOf how <*> traverse (resolveLineInput state) ls
            NoPostingBecause note -> pure (NoPosting note)
        amendsOf = \case
            CorrectEntry ref -> AmendsByCorrection <$> resolved (resolveEntry (bookLedger state) ref)
            AdjustEntry ref -> AmendsByAdjustment <$> resolved (resolveEntry (bookLedger state) ref)
        changeOf = \case
            ChangePolicy slug version ->
                resolved
                    ( maybe
                        (Left [MalformedReference slug])
                        (Right . PolicyChange . (`PolicyRef` version))
                        (mkPolicyId slug)
                    )
            ChangeEstimate -> pure EstimateChange
            ChangePresentation -> pure PresentationChange
            ChangeErrorCorrection refs ->
                ErrorCorrection <$> traverse (resolved . resolveAssessment (bookAssessments state)) refs
            ChangeNone -> pure NotAnAccountingChange


-- | 評価の 3 つの問いへの回答と、その説明（E4）。
data AnswerRequest = YesBecause Text | NoBecause Text | UndeterminedBecause Text
    deriving stock (Eq, Show)


-- | 定量的な要素。金額は機能通貨の整数で、誤謬の金額は負でもよい。
data MeasureRequest = MeasureRequest {
    mrName :: Text
    , mrMisstatement :: Integer
    , mrBenchmarkName :: Text
    , mrBenchmark :: Integer
    }
    deriving stock (Eq, Show)


{- | 評価の内容。誤謬の評価は対象の記録（@JE-@・@DEC-@・@EVT-@）と知った日（省略時は記録日）を、
重要性の判断は対象と併せて評価した誤謬の評価（@ASM-@）を指定する。
-}
data AssessmentContentRequest
    = ErrorRequest (NonEmpty Text) (Maybe Day) AnswerRequest AnswerRequest AnswerRequest ErrorConclusion
    | MaterialityRequest (NonEmpty Text) [Text] [MeasureRequest] [QualitativeFactor] Materiality
    deriving stock (Eq, Show)


data AssessmentRequest = AssessmentRequest {
    asContent :: AssessmentContentRequest
    , asReason :: Text
    , asStandards :: [StandardRef]
    }
    deriving stock (Eq, Show)


-- | 判断者・判断日と、知った日の既定値は、リクエストではなく実行の文脈から与える。
resolveAssessmentInput
    :: BookState
    -> Actor
    -> Day
    -> (Maybe Day -> KnowledgeInput)
    -> AssessmentRequest
    -> Resolving AssessmentInput
resolveAssessmentInput state actor decidedOn knowledge request =
    (\content reason -> AssessmentInput content reason (asStandards request) actor decidedOn)
        <$> contentOf (asContent request)
        <*> resolved (resolveReason "reason" (asReason request))
    where
        contentOf = \case
            ErrorRequest subjects knownOn existed obtainable reasonable conclusion ->
                (\refs a b c -> ErrorInput refs (knowledge knownOn) a b c conclusion)
                    <$> traverse (resolved . resolveSubject state) subjects
                    <*> answer "information existed" existed
                    <*> answer "reasonably obtainable" obtainable
                    <*> answer "original judgement reasonable" reasonable
            MaterialityRequest targets others measures factors conclusion ->
                (\ts os -> MaterialityInput ts os (map measure measures) factors conclusion)
                    <$> traverse assessment targets
                    <*> traverse assessment others
        assessment = resolved . resolveAssessment (bookAssessments state)
        answer field = \case
            YesBecause text -> Yes <$> resolved (resolveReason field text)
            NoBecause text -> No <$> resolved (resolveReason field text)
            UndeterminedBecause text -> Undetermined <$> resolved (resolveReason field text)
        measure (MeasureRequest name amount benchmarkName benchmark) =
            Measure name (Money JPY amount) benchmarkName (Money JPY benchmark)


-- | 判断の確定時に作る仕訳。通常の仕訳として作り、@jrPost@ なら同じ Tx で確定する。
data JournalRequest = JournalRequest {
    jrDescription :: Text
    , jrPost :: Bool
    }
    deriving stock (Eq, Show)


{- | 判断の確定時に作る仕訳の指定。訂正なら、取り消すグループの各仕訳に @spare@ から反対仕訳の識別子を割り当てる。
グループが要求の後に変わっていれば、ドメインが拒否する。
-}
toJournalTarget :: LedgerState -> Outcome -> EntryId -> [EntryId] -> JournalRequest -> JournalTarget
toJournalTarget ledger outcome entry spare request =
    JournalTarget {
        targetEntry = entry
        , targetKind = Regular
        , targetDescription = jrDescription request
        , targetPost = jrPost request
        , targetPostingKey = Nothing
        , targetReversals = zipWith const spare group
        }
    where
        group = case outcome of
            Postings _ (Just (AmendsByCorrection root)) -> correctionGroup root ledger
            _ -> []


-- | 消込の配分。発生側と決済側の仕訳明細を @JE-xxxxxxxx/n@ の形で指定する。
data AllocationRequest = AllocationRequest {
    arOrigination :: Text
    , arResolution :: Text
    , arAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 消込の内容（記録と訂正で共有する）。科目はコードで指定する。
data ClearingRequest = ClearingRequest {
    crAccount :: Text
    , crDate :: Day
    , crAllocations :: [AllocationRequest]
    , crMemo :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveClearingInput :: BookState -> ClearingRequest -> Resolving ClearingInput
resolveClearingInput state request =
    ( \account allocations ->
        ClearingInput {
            ciAccount = account
            , ciAppliedOn = crDate request
            , ciAllocations = allocations
            , ciMemo = crMemo request
            }
    )
        <$> resolved (resolveAccount (bookChart state) (crAccount request))
        <*> traverse allocation (crAllocations request)
    where
        allocation a =
            AllocationInput
                <$> resolved (resolveLine (bookLedger state) (arOrigination a))
                <*> resolved (resolveLine (bookLedger state) (arResolution a))
                <*> resolved (resolveAmount (arAmount a))


-- | 証憑のファイル。内容ハッシュ・大きさ・種類は Infrastructure がファイルから求めて渡す。
data EvidenceFileRequest = EvidenceFileRequest {
    efHash :: Text
    , efSize :: Integer
    , efMediaType :: Text
    , efOriginalName :: Text
    , efKind :: DocumentKind
    , efMethod :: AcquisitionMethod
    , efSource :: Maybe Text
    -- ^ 取得元（送信者・URL など）
    , efNote :: Maybe Text
    , efScan :: Maybe ScanInfo
    -- ^ スキャナ保存の読み取り情報（スキャンした紙のときだけ）
    }
    deriving stock (Eq, Show)


-- | 原本の識別子と、取得した主体・日時（記録する主体と日時）を添えて、取得した原本にする。
resolveEvidenceInput
    :: ArtifactId -> Actor -> UTCTime -> EvidenceFileRequest -> Resolving EvidenceInput
resolveEvidenceInput artifact actor at request =
    ( \hash ->
        EvidenceInput {
            eiArtifact = artifact
            , eiHash = hash
            , eiSize = efSize request
            , eiMediaType = efMediaType request
            , eiOriginalName = efOriginalName request
            , eiAcquisition = Acquisition (efMethod request) at actor (efSource request) (efScan request)
            , eiKind = efKind request
            , eiNote = efNote request
            }
    )
        <$> resolved (resolveContentHash (efHash request))


-- | 定額法の見積り：耐用年数（月数）と残存価額。妥当性はドメインが判断する。
data EstimateRequest = EstimateRequest {
    erUsefulLifeMonths :: Int
    , erResidual :: Integer
    }
    deriving stock (Eq, Show)


toEstimateInput :: EstimateRequest -> EstimateInput
toEstimateInput request = EstimateInput (erUsefulLifeMonths request) (Money JPY (erResidual request))


-- | 締めで承認する検証（警告・未実施）。承認には理由を必須とする。
data AckRequest = AckRequest {
    akCheck :: Text
    , akReason :: Text
    }
    deriving stock (Eq, Show)


resolveAck :: AckRequest -> Resolving Ack
resolveAck request = Ack (akCheck request) <$> resolved (resolveReason "reason" (akReason request))


-- | 拠点の内容（帳簿の作成・拠点の登録と変更）。名称・住所の妥当性はドメインが判断する。
data OfficeRequest = OfficeRequest {
    orName :: Text
    , orPostalCode :: Maybe Text
    , orAddress :: Text
    , orOpenedOn :: Day
    }
    deriving stock (Eq, Show)


toOfficeInput :: OfficeRequest -> OfficeInput
toOfficeInput r = OfficeInput (orName r) (OfficeAddress (orPostalCode r) (orAddress r :| [])) (orOpenedOn r)


-- | 取引先の内容（FR-MST-004）。登録番号は記載のまま受け取り、形式（MS7）をここで確かめる。
data CounterpartyRequest = CounterpartyRequest {
    cpName :: Text
    , cpKana :: Maybe Text
    , cpRegistrationNumber :: Maybe Text
    , cpRoles :: NonEmpty CounterpartyRole
    }
    deriving stock (Eq, Show)


resolveCounterpartyInput :: CounterpartyRequest -> Resolving CounterpartyInput
resolveCounterpartyInput request =
    (\number -> CounterpartyInput (cpName request) (cpKana request) number (cpRoles request))
        <$> traverse registration (cpRegistrationNumber request)
    where
        registration raw =
            resolved (maybe (Left [InvalidRegistrationNumber raw]) Right (mkInvoiceRegistrationNumber raw))


{- | 仕訳辞書の明細。科目はコード、補助科目は科目の中のコード、取引先は短縮 ID（@CP-@）で指定する。
金額は空欄にでき、記帳のときに入力する（FR-MST-005）。
-}
data TemplateLineRequest = TemplateLineRequest {
    tlrAccount :: Text
    , tlrSubaccount :: Maybe Text
    , tlrCounterparty :: Maybe Text
    , tlrSide :: Side
    , tlrAmount :: Maybe Integer
    }
    deriving stock (Eq, Show)


-- | 仕訳辞書の内容（FR-MST-005）。参照が使えるかはドメインが判断する。
data JournalTemplateRequest = JournalTemplateRequest {
    jtrName :: Text
    , jtrSearchTerms :: [Text]
    , jtrDescription :: Text
    , jtrLines :: NonEmpty TemplateLineRequest
    }
    deriving stock (Eq, Show)


resolveJournalTemplateInput :: BookState -> JournalTemplateRequest -> Resolving JournalTemplateInput
resolveJournalTemplateInput state request =
    JournalTemplateInput (jtrName request) (jtrSearchTerms request) (jtrDescription request)
        <$> traverse lineOf (jtrLines request)
    where
        chart = bookChart state
        lineOf line =
            ( \(account, subaccount) party amount ->
                TemplateLine account subaccount party (tlrSide line) amount
            )
                <$> resolved accountOf
                <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (tlrCounterparty line)
                <*> traverse (resolved . resolveAmount) (tlrAmount line)
            where
                accountOf = do
                    account <- resolveAccount chart (tlrAccount line)
                    (account,) <$> traverse (resolveSubaccount chart account (tlrAccount line)) (tlrSubaccount line)
