{- | 永続化のテストに使う帳簿の履歴。ユースケースを順に実行し、Tx ヘッダとイベントを記録する。

全種類のイベントを少なくとも一度生むことを目的とする（符号化の往復の網羅性。設計書 §8.2 Step 0）。
識別子は Tx ごとに末尾 8 桁が異なるように供給するので、応答の短縮 ID は後の記録と衝突しない。
-}
module Support.History
    ( Recorded
    , History (..)
    , historyEnv
    , Recorder
    , recording
    , commit
    , commitWithAcks
    , richHistory
    , closingHistory
    )
where

import Control.Monad (void)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), nominalDay, secondsToDiffTime)
import Data.Time.LocalTime (minutesToTimeZone)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Assessment.SupersedeAssessment (supersedeAssessment)
import Application.Command.Assessment.WithdrawAssessment (withdrawAssessment)
import Application.Command.Asset.DisposeAsset (disposeAsset)
import Application.Command.Asset.EstablishValuation (establishValuation)
import Application.Command.Asset.MarkAvailable (markAvailable)
import Application.Command.Asset.RegisterResource (registerResource)
import Application.Command.Asset.ReviseEstimate (reviseEstimate)
import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Book.ChangeBookSetting (changeBookSetting)
import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Contract (changeContract, registerContract, terminateContract)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Chart.ChangeSubaccount (changeSubaccount)
import Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Application.Command.Chart.DeactivateSubaccount (deactivateSubaccount)
import Application.Command.Chart.MoveAccount (moveAccount)
import Application.Command.Chart.ReactivateAccount (reactivateAccount)
import Application.Command.Chart.ReactivateSubaccount (reactivateSubaccount)
import Application.Command.Chart.RenameAccount (renameAccount)
import Application.Command.Chart.SetSubaccountRequirement (setSubaccountRequirement)
import Application.Command.Clearing.CancelClearing (cancelClearing)
import Application.Command.Clearing.CorrectClearing (correctClearing)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.CloseYear (closeYear)
import Application.Command.Closing.ReopenClose (reopenClose)
import Application.Command.Decision.ConfirmDecision (confirmDecision)
import Application.Command.Decision.ProposeDecision (proposeDecision)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Application.Command.Decision.WithdrawProposal (withdrawProposal)
import Application.Command.Env
import Application.Command.Error (AppError (..), requested)
import Application.Command.Evidence.ChangeEvidenceCounterparty (changeEvidenceCounterparty)
import Application.Command.Evidence.ConfirmDocumentFields (confirmDocumentFields)
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.Evidence.RevokeWaiver (revokeWaiver)
import Application.Command.Evidence.SupersedeEvidence (supersedeEvidence)
import Application.Command.Evidence.UnlinkEvidence (unlinkEvidence)
import Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Command.Fact.ConfirmFact (confirmFact)
import Application.Command.Fact.DiscardDraftFact (discardDraftFact)
import Application.Command.Fact.EditDraftFact (editDraftFact)
import Application.Command.Fact.LinkFacts (linkFacts)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Fact.RecordObservedFact (recordObservedFact)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Fact.RevokeFactLink (revokeFactLink)
import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Command.Ingestion.MarkDuplicate (markDuplicate)
import Application.Command.Ingestion.RejectCandidate (rejectCandidate)
import Application.Command.Ingestion.UnresolveObservation (unresolveObservation)
import Application.Command.Journal.AddJournalLine (addJournalLine)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.DiscardDraftJournal (discardDraftJournal)
import Application.Command.Journal.EditJournalHeader (editJournalHeader)
import Application.Command.Journal.EditJournalLine (editJournalLine)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.RemoveJournalLine (removeJournalLine)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Application.Command.Master.ChangeCounterparty (changeCounterparty)
import Application.Command.Master.ChangeOffice (changeOffice)
import Application.Command.Master.CloseOffice (closeOffice)
import Application.Command.Master.DeactivateCounterparty (deactivateCounterparty)
import Application.Command.Master.ReactivateCounterparty (reactivateCounterparty)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Command.Reconciliation.ConfirmReconciliation (confirmReconciliation)
import Application.Command.Reconciliation.JustifyDifference (justifyDifference)
import Application.Command.Reconciliation.PairItems (pairItems)
import Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Application.Command.Reconciliation.UnpairItems (unpairItems)
import Application.Command.Reporting.ApproveReport (approveReport)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Reporting.IssueReport (issueReport)
import Application.Command.Run (commitCommands)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Assessment.ConfirmAssessment
import Application.Port.Assessment.ProposeAssessment
import Application.Port.Assessment.SupersedeAssessment
import Application.Port.Assessment.WithdrawAssessment
import Application.Port.Asset.DisposeAsset
import Application.Port.Asset.MarkAvailable
import Application.Port.Asset.RegisterResource
import Application.Port.Asset.ReviseEstimate
import Application.Port.Asset.RunDepreciation
import Application.Port.Book.ChangeBookSetting
import Application.Port.Chart.AddAccount
import Application.Port.Chart.AddSubaccount
import Application.Port.Chart.ChangeSubaccount
import Application.Port.Chart.DeactivateAccount
import Application.Port.Chart.DeactivateSubaccount
import Application.Port.Chart.MoveAccount
import Application.Port.Chart.ReactivateAccount
import Application.Port.Chart.ReactivateSubaccount
import Application.Port.Chart.RenameAccount
import Application.Port.Chart.SetSubaccountRequirement
import Application.Port.Clearing.CancelClearing
import Application.Port.Clearing.CorrectClearing
import Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Application.Port.Closing.ClosePeriod
import Application.Port.Closing.CloseYear
import Application.Port.Closing.ReopenClose
import Application.Port.Decision.ConfirmDecision
import Application.Port.Decision.ProposeDecision
import Application.Port.Decision.RecordDecision
import Application.Port.Decision.SupersedeDecision
import Application.Port.Decision.WithdrawProposal
import Application.Port.Evidence.ChangeEvidenceCounterparty
import Application.Port.Evidence.ConfirmDocumentFields
import Application.Port.Evidence.LinkEvidence
import Application.Port.Evidence.RegisterEvidence
import Application.Port.Evidence.RevokeWaiver
import Application.Port.Evidence.SupersedeEvidence
import Application.Port.Evidence.UnlinkEvidence
import Application.Port.Evidence.WaiveEvidence
import Application.Port.Evidence.WithdrawEvidence
import Application.Port.Fact.ConfirmFact
import Application.Port.Fact.DiscardDraftFact
import Application.Port.Fact.EditDraftFact
import Application.Port.Fact.LinkFacts
import Application.Port.Fact.RecordFact
import Application.Port.Fact.RecordObservedFact
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Fact.RevokeFactLink
import Application.Port.Ingestion.DefineImportProfile
import Application.Port.Ingestion.IdentifyObservation
import Application.Port.Ingestion.IgnoreObservation
import Application.Port.Ingestion.ImportStatement
import Application.Port.Ingestion.MarkDuplicate
import Application.Port.Ingestion.RejectCandidate
import Application.Port.Ingestion.UnresolveObservation
import Application.Port.Journal.AddJournalLine
import Application.Port.Journal.CreateDraftJournal
import Application.Port.Journal.DiscardDraftJournal
import Application.Port.Journal.EditJournalHeader
import Application.Port.Journal.EditJournalLine
import Application.Port.Journal.PostJournal
import Application.Port.Journal.RemoveJournalLine
import Application.Port.Journal.ReverseJournal
import Application.Port.LegalRule.AdoptRuleSet (AdoptRuleSetRequest (..))
import Application.Port.Master.ChangeCounterparty
import Application.Port.Master.ChangeOffice
import Application.Port.Master.CloseOffice
import Application.Port.Master.DeactivateCounterparty
import Application.Port.Master.ReactivateCounterparty
import Application.Port.Contract
import Application.Port.Master.RegisterCounterparty
import Application.Port.Master.RegisterOffice
import Application.Port.Period.AddFiscalYear
import Application.Port.Policy.AdoptPolicyVersion
import Application.Port.Reconciliation.ConfirmReconciliation
import Application.Port.Reconciliation.JustifyDifference
import Application.Port.Reconciliation.PairItems
import Application.Port.Reconciliation.StartReconciliation
import Application.Port.Reconciliation.UnpairItems
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))
import Application.Port.Resolve.Error (RequestError, resolved)
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
    ( displayAssessmentIn
    , displayEntryIn
    , resolveAssessment
    , resolveEntry
    , resolveEvidence
    )
import Application.Port.Transaction.RecordTransaction
import Domain.Assessment (FactorKind (..), Materiality (..), QualitativeFactor (..))
import Domain.Book
    ( BookCommand
        ( Redact
        , WriteEvidence
        , WriteLegalRules
        , WritePreservation
        , WriteStorage
        , WriteTax
        , WriteTaxpayer
        )
    , BookError (..)
    , BookState
    , TxHeader
    , bookAssessments
    , bookContracts
    , bookEvidence
    , bookLedger
    , emptyBookState
    , emptyCheckInputs
    )
import Domain.Book.Account (Side (..))
import Domain.Closing (ClosingError (..))
import Domain.Contract
import Domain.Event (DomainEvent)
import Domain.Evidence
    ( DocumentFields (..)
    , DocumentKind (BankStatement)
    , EvidenceCommand (RecordDocumentFields)
    , WaiverKind (..)
    , noDocumentFields
    )
import Domain.Fact (FactKind (..), FactRelationKind (..), InitialFactStatus (..))
import Domain.Ingestion (RawRow (..))
import Domain.LegalRule (LegalRule (..), LegalRuleCommand (..))
import Domain.Policy (StandardRef (IAS1), Treatment (..))
import Domain.Reconciliation (DifferenceKind (..))
import Domain.Reporting (Issuance (..), IssueChannel (..), ReportBasis (..), ReportKind (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Check (checkId)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Taxpayer (PeriodProfile (..))
import Support.AppFixtures
    ( bankProfile
    , capitalize
    , createRequest
    , draftRequest
    , errorAssessment
    , evidenceRequest
    , payment
    , primaryOffice
    , purchase
    , purchaseContent
    , resourceRequest
    , ruleSet
    , statementRequest
    , statementRows
    , supplierRequest
    , valuationRequest
    )
import Support.Rules (bundledRule, bundledRules)
import Support.TaxpayerFixtures (individualProfile)

import Domain.Evidence qualified as Evidence
import Domain.Preservation qualified as Preservation
import Domain.Redaction qualified as Redaction
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


-- | 一つの Tx：ヘッダとイベント。
type Recorded = (TxHeader, NonEmpty DomainEvent)


-- | 記録した Tx（記録順）と、最後の状態。
data History = History
    { historyState :: BookState
    , historyTxs :: [Recorded]
    }


{- | @seed@ 番目の Tx の実行文脈。Tx の識別子と記録の識別子の末尾 8 桁は、Tx ごとに異なる。
記録日時は Tx の順に 1 秒ずつ進める。
-}
historyEnv :: Word64 -> CommandEnv
historyEnv seed =
    CommandEnv
        { envActor = User "owner"
        , envRecordedAt = UTCTime (fromGregorian 2027 3 1) (secondsToDiffTime (fromIntegral seed))
        , envBookZone = minutesToTimeZone 540
        , envIds =
            mkIdSupply \n ->
                UUID.fromWords64 (0x0197000000007000 + seed) (0x8000000000000000 + seed * 0x10000 + fromIntegral n)
        }


newtype Recorder = Recorder (IORef History)


recording :: (Recorder -> IO ()) -> IO History
recording steps = do
    ref <- newIORef (History emptyBookState [])
    steps (Recorder ref)
    readIORef ref


-- | 応答の短縮 ID を確定直後の状態で正式な ID に解決する（後の記録と衝突し得るため）。
keepId
    :: (BookState -> Text -> Either [RequestError] i)
    -> (r -> Text)
    -> Either AppError (Committed r)
    -> Either AppError (Committed i)
keepId resolve field result = do
    c <- result
    i <- either (Left . InvalidRequest) Right (resolve (committedState c) (field (committedResponse c)))
    pure (i <$ c)


-- | ユースケースを次の Tx として実行し、応答を返す。拒否されたらテスト失敗（どの手順かを示す）。
commit
    :: Show e => Recorder -> String -> (CommandEnv -> BookState -> Either e (Committed r)) -> IO r
commit (Recorder ref) label run = do
    History state txs <- readIORef ref
    case run (historyEnv (fromIntegral (length txs) + 1)) state of
        Left e -> fail (label <> ": " <> show e)
        Right c -> do
            modifyIORef' ref \_ -> History (committedState c) (txs <> [(committedTx c, committedEvents c)])
            pure (committedResponse c)


leaseInput :: ContractInput
leaseInput =
    ContractInput
        { contractTitle = "事務所の賃貸借"
        , contractKind = LeaseContract
        , contractCounterparty = Nothing
        , contractStartsOn = fromGregorian 2027 4 1
        , contractEndsOn = Just (fromGregorian 2029 3 31)
        , contractRenewal = AutoRenewal 24
        , contractNoticeDays = 90
        , contractPayment = Just (PaymentTerms (Money JPY 120000) (BillingCycle 1) (fromGregorian 2027 4 30))
        , contractNote = Nothing
        }


-- | 締め：承認が必要な検証を一度ドメインに尋ね、すべてに理由を付けて実行する。
commitWithAcks
    :: Recorder
    -> String
    -> ([AckRequest] -> CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO r
commitWithAcks recorder@(Recorder ref) label run = do
    History state txs <- readIORef ref
    acks <- case run [] (historyEnv (fromIntegral (length txs) + 1)) state of
        Left (Rejected [BookClosingError (Unacknowledged checks)]) ->
            pure [AckRequest (checkId c) "内容を確認済み" | c <- checks]
        _ -> pure []
    commit recorder label (run acks)


line :: Text -> Side -> Integer -> LineRequest
line account side amount = LineRequest account side amount Nothing Nothing Nothing Nothing Nothing


-- | 締め以外のすべての種類のイベントを含む履歴。
richHistory :: IO History
richHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    _ <- commit r "rename book" \e s ->
        changeBookSetting e s (ChangeBookSettingRequest (RenameBookTo "my-shop") "屋号の変更")

    -- 勘定科目・会計年度・方針
    _ <- commit r "add account" \e s ->
        addAccount e s (AddAccountRequest "5198" "臨時費" "51" True False False False)
    _ <- commit r "rename account" \e s ->
        renameAccount e s (RenameAccountRequest "5198" "5197" "臨時の費用" "名称の整理")
    _ <- commit r "move account" \e s -> moveAccount e s (MoveAccountRequest "5197" "53" "表示区分の見直し")
    _ <- commit r "deactivate account" \e s ->
        deactivateAccount e s (DeactivateAccountRequest "5197" "使用しない")
    _ <- commit r "reactivate account" \e s ->
        reactivateAccount e s (ReactivateAccountRequest "5197" "再び使用する")

    -- 補助科目（普通預金の口座別。必須にしてから任意に戻す）
    _ <- commit r "add subaccount" \e s -> addSubaccount e s (AddSubaccountRequest "1012" "01" "みずほ銀行")
    _ <- commit r "add second subaccount" \e s -> addSubaccount e s (AddSubaccountRequest "1012" "02" "三井住友銀行")
    _ <- commit r "change subaccount" \e s ->
        changeSubaccount e s (ChangeSubaccountRequest "1012" "02" "02" "三井住友銀行 本店" "名称の整理")
    _ <- commit r "require subaccount" \e s ->
        setSubaccountRequirement e s (SetSubaccountRequirementRequest "1012" True "口座別に管理")
    _ <- commit r "deactivate subaccount" \e s ->
        deactivateSubaccount e s (DeactivateSubaccountRequest "1012" "02" "解約")
    _ <- commit r "reactivate subaccount" \e s ->
        reactivateSubaccount e s (ReactivateSubaccountRequest "1012" "02" "再開")
    _ <- commit r "relax subaccount requirement" \e s ->
        setSubaccountRequirement e s (SetSubaccountRequirementRequest "1012" False "全体で管理")

    -- 拠点（主たる拠点の閉鎖は後継への切替と同じ Tx）
    branch <-
        responseOffice <$> commit r "register office" \e s ->
            registerOffice
                e
                s
                (RegisterOfficeRequest (OfficeRequest "大阪支店" Nothing "大阪府大阪市北区1-1" (fromGregorian 2027 4 1)))
    _ <- commit r "change office" \e s ->
        changeOffice
            e
            s
            ( ChangeOfficeRequest
                branch
                (OfficeRequest "大阪支店" (Just "530-0001") "大阪府大阪市北区梅田1-1" (fromGregorian 2027 4 1))
                "移転"
            )
    _ <- commit r "close primary office" \e s ->
        closeOffice
            e
            s
            (CloseOfficeRequest (primaryOffice s) (fromGregorian 2027 9 30) (Just branch) "本店の移転")

    -- 取引先（無効化は削除ではない）
    supplier <-
        responseCounterparty <$> commit r "register counterparty" \e s ->
            registerCounterparty e s (RegisterCounterpartyRequest supplierRequest)
    _ <- commit r "change counterparty" \e s ->
        changeCounterparty
            e
            s
            (ChangeCounterpartyRequest supplier supplierRequest {cpKana = Nothing} "フリガナの誤り")
    _ <- commit r "deactivate counterparty" \e s ->
        deactivateCounterparty e s (DeactivateCounterpartyRequest supplier "取引停止")
    _ <- commit r "reactivate counterparty" \e s ->
        reactivateCounterparty e s (ReactivateCounterpartyRequest supplier "取引再開")

    -- 契約台帳（登録・変更・解約）
    _ <- commit r "register contract" \e s ->
        registerContract e s (RegisterContractRequest leaseInput)
    _ <- commit r "change contract" \e s ->
        changeContract
            e
            s
            ( ChangeContractRequest
                (contractId (maybe (error "contract not registered") id (listToMaybe (findAllContracts (bookContracts s)))))
                leaseInput {contractNoticeDays = 60}
                (either (error . show) id (mkReason "申出期限の訂正"))
            )
    _ <- commit r "terminate contract" \e s ->
        terminateContract
            e
            s
            ( TerminateContractRequest
                (contractId (maybe (error "contract not registered") id (listToMaybe (findAllContracts (bookContracts s)))))
                (fromGregorian 2027 12 31)
                (either (error . show) id (mkReason "移転のため解約"))
            )
    _ <- commit r "add fiscal year" \e s ->
        addFiscalYear e s (AddFiscalYearRequest (fromGregorian 2028 1 1) (fromGregorian 2028 12 31))
    _ <- commit r "adopt policy" \e s ->
        adoptPolicyVersion
            e
            s
            (AdoptPolicyVersionRequest Prospective (fromGregorian 2027 7 1) Nothing (Just 200000) "資産計上基準の見直し")

    -- 経済的事実
    discarded <-
        responseRecordedFact <$> commit r "record draft fact" \e s ->
            recordFact e s (RecordFactRequest Nothing purchaseContent AsDraft "請求書に基づき手入力")
    _ <- commit r "edit draft fact" \e s ->
        editDraftFact e s (EditDraftFactRequest discarded purchaseContent {fcAmount = 110000})
    _ <- commit r "discard draft fact" \e s -> discardDraftFact e s (DiscardDraftFactRequest discarded)
    equipment <-
        responseRecordedFact <$> commit r "record fact to confirm" \e s ->
            recordFact e s (RecordFactRequest Nothing purchaseContent AsDraft "請求書に基づき手入力")
    _ <- commit r "confirm fact" \e s -> confirmFact e s (ConfirmFactRequest equipment)
    revised <-
        responseRecordedFact <$> commit r "record fact to revise" \e s ->
            recordFact
                e
                s
                (RecordFactRequest Nothing purchaseContent {fcDescription = "別の購入"} AsConfirmed "手入力")
    _ <- commit r "revise fact" \e s ->
        reviseFact
            e
            s
            (ReviseFactRequest Nothing revised CorrectsRecord purchaseContent {fcAmount = 90000} "金額の誤り")
    factLink <-
        responseFactLink <$> commit r "link facts" \e s ->
            linkFacts e s (LinkFactsRequest revised equipment RelatedTo Nothing)
    _ <- commit r "revoke fact link" \e s -> revokeFactLink e s (RevokeFactLinkRequest factLink "関係の誤り")
    retracted <-
        responseRecordedFact <$> commit r "record fact to retract" \e s ->
            recordFact e s (RecordFactRequest Nothing purchaseContent AsConfirmed "手入力")
    _ <- commit r "retract fact" \e s -> retractFact e s (RetractFactRequest Nothing retracted "二重登録")

    -- 評価判断
    original <- commit r "propose error assessment" \e s ->
        keepId (resolveAssessment . bookAssessments) responseProposedAssessment $
            proposeAssessment e s (ProposeAssessmentRequest (errorAssessment equipment))
    _ <- commit r "confirm assessment" \e s ->
        confirmAssessment e s (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) original))
    assessed <- commit r "supersede assessment" \e s ->
        keepId (resolveAssessment . bookAssessments) responseSupersedingAssessment $
            supersedeAssessment
                e
                s
                ( SupersedeAssessmentRequest
                    (displayAssessmentIn (bookAssessments s) original)
                    (errorAssessment equipment)
                    "回答の見直し"
                )
    withdrawnAssessment <- commit r "propose another assessment" \e s ->
        keepId (resolveAssessment . bookAssessments) responseProposedAssessment $
            proposeAssessment e s (ProposeAssessmentRequest (errorAssessment equipment))
    _ <- commit r "withdraw assessment" \e s ->
        withdrawAssessment
            e
            s
            (WithdrawAssessmentRequest (displayAssessmentIn (bookAssessments s) withdrawnAssessment) "取下げ")
    materiality <- commit r "propose materiality" \e s ->
        keepId (resolveAssessment . bookAssessments) responseProposedAssessment $
            proposeAssessment
                e
                s
                ( ProposeAssessmentRequest
                    ( AssessmentRequest
                        ( MaterialityRequest
                            (displayAssessmentIn (bookAssessments s) assessed :| [])
                            []
                            [MeasureRequest "誤謬の金額" 10000 "税引前利益" 0]
                            [QualitativeFactor Fraud False "不正の兆候なし"]
                            NotMaterial
                        )
                        "重要でない"
                        [IAS1]
                    )
                )
    _ <- commit r "confirm materiality" \e s ->
        confirmAssessment
            e
            s
            (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) materiality))

    -- 会計判断
    withdrawn <-
        responseProposedDecision <$> commit r "propose decision to withdraw" \e s ->
            proposeDecision e s (ProposeDecisionRequest (capitalize equipment))
    _ <- commit r "withdraw proposal" \e s -> withdrawProposal e s (WithdrawProposalRequest withdrawn "取下げ")
    proposal <-
        responseProposedDecision <$> commit r "propose decision" \e s ->
            proposeDecision e s (ProposeDecisionRequest (capitalize equipment))
    acquired <- commit r "confirm decision" \e s ->
        keepId (\state -> resolveEntry (bookLedger state)) (fromMaybe "" . responseConfirmedEntry) $
            confirmDecision e s (ConfirmDecisionRequest proposal (Just (JournalRequest "機材の購入" True)))
    _ <- commit r "supersede decision" \e s ->
        supersedeDecision
            e
            s
            ( SupersedeDecisionRequest
                proposal
                (capitalize equipment)
                    { drTreatment = Expense
                    , drOutcome = PostLines (line "5110" Debit 100000 :| [line "2012" Credit 100000])
                    , drReason = Just "少額のため費用処理"
                    , drChange = Just ChangeNone
                    , drPeriodEffects = []
                    , drImpracticable = Nothing
                    }
                "費用処理に変更"
                (Just (JournalRequest "消耗品として費用処理" False))
            )

    -- 仕訳の訂正方式（誤謬の訂正として）
    let
        amend how lines' s =
            (capitalize equipment)
                { drOutcome = AmendLines (how (displayEntryIn (bookLedger s) acquired)) lines'
                , drEffectiveOn = fromGregorian 2027 2 25
                , drReason = Just "請求書の金額に合わせる"
                , drChange = Just (ChangeErrorCorrection (displayAssessmentIn (bookAssessments s) assessed :| []))
                , drPeriodEffects = []
                , drImpracticable = Nothing
                }
    _ <- commit r "adjust journal" \e s ->
        recordDecision
            e
            s
            ( RecordDecisionRequest
                (amend AdjustEntry (line "2012" Debit 10000 :| [line "1111" Credit 10000]) s)
                (Just (JournalRequest "取得原価の差額修正" True))
            )
    _ <- commit r "correct journal" \e s ->
        recordDecision
            e
            s
            ( RecordDecisionRequest
                (amend CorrectEntry (line "1111" Debit 80000 :| [line "2012" Credit 80000]) s)
                (Just (JournalRequest "機材の購入（訂正）" True))
            )

    -- 手入力の仕訳
    manual <-
        responseDraftEntry <$> commit r "create draft journal" \e s -> createDraftJournal e s draftRequest
    added <-
        responseAddedLine <$> commit r "add journal line" \e s ->
            addJournalLine e s (AddJournalLineRequest manual (line "5105" Debit 500))
    _ <- commit r "edit journal line" \e s ->
        editJournalLine e s (EditJournalLineRequest added (line "5105" Debit 400))
    _ <- commit r "remove journal line" \e s -> removeJournalLine e s (RemoveJournalLineRequest added)
    _ <- commit r "edit journal header" \e s ->
        editJournalHeader e s (EditJournalHeaderRequest manual (fromGregorian 2027 2 16) "消耗品の購入（訂正）")
    _ <- commit r "post journal" \e s -> postJournal e s (PostJournalRequest manual [])
    abandoned <-
        responseDraftEntry <$> commit r "create draft to discard" \e s -> createDraftJournal e s draftRequest
    _ <- commit r "discard draft journal" \e s -> discardDraftJournal e s (DiscardDraftJournalRequest abandoned)
    _ <- commit r "reverse journal" \e s ->
        reverseJournal e s (ReverseJournalRequest manual (fromGregorian 2027 2 20) "二重計上" False)

    -- 取引と消込
    bought <- commit r "record purchase" \e s -> recordTransaction e s purchase
    paid <- commit r "record payment" \e s -> recordTransaction e s payment
    let
        allocation amount =
            ClearingRequest
                { crAccount = "2012"
                , crDate = fromGregorian 2027 2 28
                , crAllocations =
                    [AllocationRequest (responseEntry bought <> "/2") (responseEntry paid <> "/1") amount]
                , crMemo = Nothing
                }
    clearing <-
        responseClearing <$> commit r "record clearing" \e s -> recordClearing e s (allocation 60000)
    corrected <-
        responseCorrectingClearing <$> commit r "correct clearing" \e s ->
            correctClearing e s (CorrectClearingRequest clearing (allocation 50000) "金額の誤り")
    _ <- commit r "cancel clearing" \e s -> cancelClearing e s (CancelClearingRequest corrected "消込の誤り")

    -- 証憑
    invoice <-
        responseEvidence <$> commit r "register evidence" \e s -> registerEvidence e s (evidenceRequest 'a')
    evidenceLink <-
        responseLink <$> commit r "link evidence" \e s ->
            linkEvidence e s (LinkEvidenceRequest (responseFact bought) invoice (Just "請求書"))
    _ <- commit r "unlink evidence" \e s -> unlinkEvidence e s (UnlinkEvidenceRequest evidenceLink "誤った関連付け")
    reissued <-
        responseEvidence <$> commit r "register reissue" \e s -> registerEvidence e s (evidenceRequest 'b')
    _ <- commit r "supersede evidence" \e s ->
        supersedeEvidence e s (SupersedeEvidenceRequest invoice reissued "再発行")
    -- 記載事項の抽出にはまだユースケースがない（抽出する仕組みができたら置き換える）
    _ <- commit r "extract document fields" \e s -> do
        i <- requested (resolved (resolveEvidence (bookEvidence s) reissued))
        commitCommands
            e
            s
            (WriteEvidence (RecordDocumentFields i noDocumentFields {dfAmount = Just (Money JPY 110000)}) :| [])
    _ <- commit r "confirm document fields" \e s ->
        confirmDocumentFields
            e
            s
            ( ConfirmDocumentFieldsRequest
                reissued
                (Just (fromGregorian 2027 2 10))
                Nothing
                (Just 110000)
                (Just "機材商事")
                Nothing
                Nothing
                Nothing
            )
    _ <- commit r "link evidence to counterparty" \e s ->
        changeEvidenceCounterparty e s (ChangeEvidenceCounterpartyRequest reissued (Just supplier) "請求元")
    mistaken <-
        responseEvidence <$> commit r "register mistaken" \e s -> registerEvidence e s (evidenceRequest 'd')
    _ <- commit r "withdraw evidence" \e s -> withdrawEvidence e s (WithdrawEvidenceRequest mistaken "誤登録")
    waiver <-
        responseWaiver <$> commit r "waive evidence" \e s ->
            waiveEvidence e s (WaiveEvidenceRequest (responseFact paid) NotRequired "銀行振込のため")
    _ <- commit r "revoke waiver" \e s -> revokeWaiver e s (RevokeWaiverRequest waiver "領収書を入手")

    -- 法令の規則
    _ <- commit r "adopt rule set" \e s -> adoptRuleSet e s (AdoptRuleSetRequest (ruleSet "test-2027.1" 1 0.2))

    -- 取込と同一性判定
    _ <- commit r "define profile" \e s -> defineImportProfile e s (DefineImportProfileRequest "bank" bankProfile)
    statement <- commit r "import statement" \e s -> importStatement e s (statementRequest statementRows)
    (paidRow, interestRow) <- case responseObservations statement of
        [a, b] -> pure (a, b)
        other -> fail ("expected two observations, got " <> show other)
    _ <- commit r "identify observation" \e s ->
        identifyObservation e s (IdentifyObservationRequest paidRow (responseFact paid) "支払と一致")
    _ <- commit r "reject candidate" \e s ->
        rejectCandidate e s (RejectCandidateRequest interestRow (responseFact paid) "金額が異なる")
    again <-
        commit r "import again" \e s ->
            importStatement
                e
                s
                -- 摘要の表記が異なるため、自動では重複と判定されない
                (statementRequest [RawRow ["受取利息", "2027/02/28", "940,001", "1"]])
                    { isFile = (evidenceRequest 'e') {efKind = BankStatement, efMediaType = "text/csv"}
                    }
    repeated <- case responseObservations again of
        [b] -> pure b
        other -> fail ("expected one observation, got " <> show other)
    _ <- commit r "mark duplicate" \e s ->
        markDuplicate e s (MarkDuplicateRequest repeated interestRow "同じ明細の重複取込")
    _ <- commit r "ignore observation" \e s ->
        ignoreObservation e s (IgnoreObservationRequest interestRow "利息は別途処理")
    _ <- commit r "unresolve observation" \e s ->
        unresolveObservation e s (UnresolveObservationRequest interestRow "改めて処理する")
    _ <- commit r "record observed fact" \e s ->
        recordObservedFact
            e
            s
            ( RecordObservedFactRequest
                Nothing
                (interestRow :| [])
                purchaseContent {fcKind = Receipt, fcDescription = "利息", fcAmount = 1, fcCounterparty = Nothing}
                "明細から記録"
            )

    -- 照合
    reconciliation <-
        responseReconciliation <$> commit r "start reconciliation" \e s ->
            startReconciliation
                e
                s
                ( StartReconciliationRequest
                    "1012"
                    [responseImport statement]
                    (fromGregorian 2027 2 1, fromGregorian 2027 2 28)
                    Nothing
                    Nothing
                )
    let
        pairPayment =
            PairItemsRequest reconciliation paidRow (responseEntry paid <> "/2") Nothing
    _ <- commit r "pair items" \e s -> pairItems e s pairPayment
    _ <- commit r "unpair items" \e s -> unpairItems e s (UnpairItemsRequest reconciliation paidRow "対応の誤り")
    _ <- commit r "pair items again" \e s -> pairItems e s pairPayment
    _ <- commit r "justify difference" \e s ->
        justifyDifference e s (JustifyDifferenceRequest reconciliation interestRow TimingDifference "記帳待ち")
    _ <- commit r "confirm reconciliation" \e s ->
        confirmReconciliation e s (ConfirmReconciliationRequest reconciliation)

    -- 固定資産
    acquisition <-
        responseRecordedFact <$> commit r "record acquisition" \e s ->
            recordFact
                e
                s
                (RecordFactRequest Nothing purchaseContent {fcKind = ResourceAcquisition} AsConfirmed "請求書に基づき手入力")
    resource <-
        responseResource <$> commit r "register resource" \e s ->
            registerResource e s (resourceRequest acquisition) {rgAvailableOn = Nothing}
    _ <- commit r "mark available" \e s ->
        markAvailable e s (MarkAvailableRequest resource (fromGregorian 2027 2 10) "使用を開始")
    capitalization <-
        responseRecordedDecision <$> commit r "capitalize resource" \e s ->
            recordDecision
                e
                s
                ( RecordDecisionRequest
                    (capitalize acquisition)
                        { drOutcome =
                            PostLines
                                ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing (Just resource) Nothing
                                    :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing]
                                )
                        }
                    (Just (JournalRequest "機材の購入" True))
                )
    _ <- commit r "establish valuation" \e s ->
        establishValuation e s (valuationRequest resource capitalization)
    _ <- commit r "revise estimate" \e s ->
        reviseEstimate
            e
            s
            (ReviseEstimateRequest resource (fromGregorian 2027 3 1) (EstimateRequest 48 0) "使用見込みの短縮")
    _ <- commit r "depreciate february" \e s ->
        runDepreciation e s (RunDepreciationRequest "2027-02" (fromGregorian 2027 2 28) True)
    _ <- commit r "depreciate march" \e s ->
        runDepreciation e s (RunDepreciationRequest "2027-03" (fromGregorian 2027 3 31) True)
    disposal <-
        responseRecordedFact <$> commit r "record disposal" \e s ->
            recordFact
                e
                s
                ( RecordFactRequest
                    Nothing
                    purchaseContent {fcKind = ResourceDisposal, fcDescription = "機材の売却", fcAmount = 30000}
                    AsConfirmed
                    "売買契約に基づき手入力"
                )
    _ <- commit r "dispose asset" \e s ->
        disposeAsset
            e
            s
            ( DisposeAssetRequest
                resource
                disposal
                (fromGregorian 2027 3 31)
                30000
                "1011"
                "4102"
                "5199"
                "使用しなくなったため売却"
                True
            )

    -- 確定報告と締め
    ref <-
        responseReport <$> commit r "finalize report" \e s ->
            finalizeReport
                e
                s
                (FinalizeReportRequest TrialBalance (AsOf (fromGregorian 2027 3 31)) PostedOnly Nothing [] Nothing)
    _ <- commit r "approve report" \e s -> approveReport e s (ApproveReportRequest ref (fromGregorian 2027 3 31))
    _ <- commit r "issue report" \e s ->
        issueReport
            e
            s
            (IssueReportRequest ref (Issuance (fromGregorian 2027 4 1) Submission "提出先" Nothing Nothing))
    january <-
        responseClose <$> commitWithAcks r "close january" \acks e s ->
            closePeriod e s (ClosePeriodRequest "2027-01" acks emptyCheckInputs)
    _ <- commit r "reopen january" \e s -> reopenClose e s (ReopenCloseRequest january "訂正のため再開")

    -- 納税者・法定保存・保存先・税務・例外的な削除（ユースケースはまだないので、ドメインのコマンドを直接使う）
    jp <- bundledRules
    profile <- individualProfile 2027
    twoTenths <- bundledRule "consumption-tax.special-two-tenths" 1
    let
        reasonOf = either (fail . show) pure . mkReason
    exempt <- reasonOf "免税事業者に訂正"
    profileCorrected <- reasonOf "属性の訂正"
    nonTaxable <- reasonOf "非課税に訂正"
    expired <- reasonOf "保存期間の経過"
    let
        period = profilePeriod profile
        obligation = mkId 9002
        storage = mkId 9003
        location = mkId 9004
        on d = UTCTime d (secondsToDiffTime 36000)
        inBook label commands = void $ commit r label \e s -> commands s >>= commitCommands e s
        withEvidence k s = do
            i <- requested (resolved (resolveEvidence (bookEvidence s) reissued))
            artifact <-
                maybe
                    (Left (Rejected []))
                    (Right . Evidence.originalArtifact)
                    (Evidence.findEvidence i (bookEvidence s))
            pure (k i artifact :| [])
        taxInput i =
            Tax.TaxAssessmentInput
                (RefEvidence i)
                period
                [i]
                Tax.Taxable
                (Just (1 / 10))
                (Just (Money JPY 100000))
                (Just (Money JPY 10000))
                (ruleId twoTenths)
    inBook "adopt bundled rules" \_ -> pure (WriteLegalRules (AdoptRuleSet jp) :| [])
    inBook "register taxpayer" \_ ->
        pure
            ( WriteTaxpayer
                (Taxpayer.RegisterTaxpayer (mkId 9001) (Taxpayer.TaxpayerInput "山田太郎" (Just "山田商店") Taxpayer.JP))
                :| []
            )
    inBook "record period profile" \_ -> pure (WriteTaxpayer (Taxpayer.RecordPeriodProfile profile) :| [])
    inBook "select consumption tax method" \_ ->
        pure
            ( WriteTaxpayer
                ( Taxpayer.SelectConsumptionTaxMethod
                    period
                    (Taxpayer.MethodSelection Taxpayer.GeneralTaxation Map.empty Nothing Nothing)
                )
                :| []
            )
    inBook "classify evidence" $ withEvidence \i _ -> WritePreservation (Preservation.ClassifyEvidence i Nothing)
    inBook "establish obligation" $ withEvidence \i _ ->
        WritePreservation
            ( Preservation.EstablishObligation
                obligation
                i
                period
                ( Preservation.ObligationInput
                    Preservation.OtherDocuments
                    (Just (fromGregorian 2027 3 1))
                    (Just True)
                    Nothing
                )
            )
    inBook "correct period profile" \_ ->
        pure
            ( WriteTaxpayer
                (Taxpayer.CorrectPeriodProfile profile {profileConsumptionTax = Taxpayer.ExemptBusiness} exempt)
                :| []
            )
    inBook "recalculate retention" \_ -> pure (WritePreservation (Preservation.RecalculateRetention obligation profileCorrected) :| [])
    inBook "declare practice" \_ ->
        pure
            ( WritePreservation
                ( Preservation.DeclarePractice
                    period
                    (Preservation.PracticeDeclaration Preservation.SalesThresholdExemption Map.empty)
                )
                :| []
            )
    identity <- maybe (fail "storage identity") pure (Storage.mkStorageIdentity "volume:0f3c-55aa")
    inBook "register storage" \_ ->
        pure
            ( WriteStorage
                ( Storage.RegisterStorage
                    storage
                    ( Storage.StorageInput
                        Storage.ExternalDisk
                        identity
                        (Set.fromList [Storage.ReadObject, Storage.VerifyObject])
                        []
                    )
                )
                :| []
            )
    inBook "register location" $ withEvidence \i artifact ->
        WriteStorage
            ( Storage.RegisterLocation
                location
                ( Storage.LocationInput
                    i
                    (Evidence.artifactId artifact)
                    storage
                    (Storage.SealedLocator "sealed:00")
                    "山田"
                    1
                )
                (on (fromGregorian 2027 3 2))
            )
    inBook "verify original" $ withEvidence \_ artifact ->
        WriteStorage
            ( Storage.RecordVerification
                ( Storage.Verification
                    (mkId 9005)
                    location
                    Storage.ContentHashVerified
                    (on (fromGregorian 2027 3 3))
                    (User "owner")
                    "sha256"
                    (Just (Evidence.artifactHash artifact))
                    (Just (Evidence.artifactHash artifact))
                    Storage.Passed
                )
            )
    inBook "observe location" \_ ->
        pure
            ( WriteStorage (Storage.RecordAvailability location Storage.Online (on (fromGregorian 2027 3 4)))
                :| []
            )
    inBook "record preservation" $ withEvidence \i _ ->
        WritePreservation
            ( Preservation.RecordPreservation
                ( Preservation.PreservationRecord
                    (mkId 9006)
                    i
                    (Just obligation)
                    (Preservation.TamperPrevention Preservation.TimestampReceived)
                    (on (fromGregorian 2027 3 4))
                    (User "owner")
                    "受領時のタイムスタンプ"
                    (Just location)
                )
            )
    inBook "assess compliance" $ withEvidence \i _ ->
        WritePreservation
            (Preservation.AssessCompliance (mkId 9007) i (on (fromGregorian 2027 3 5)) (30 * nominalDay) Nothing)
    inBook "assess tax" $ withEvidence \i _ -> WriteTax (Tax.AssessTax (mkId 9008) (taxInput i) (on (fromGregorian 2027 3 5)))
    inBook "reassess tax" $ withEvidence \i _ ->
        WriteTax
            ( Tax.ReassessTax
                (mkId 9009)
                (mkId 9008)
                (taxInput i) {Tax.taxCategory = Tax.NonTaxable}
                (on (fromGregorian 2027 3 6))
                nonTaxable
            )
    inBook "release obligation" \_ ->
        pure
            (WritePreservation (Preservation.ReleaseObligation obligation expired (fromGregorian 2040 1 1)) :| [])
    inBook "redact original" $ withEvidence \i _ -> Redact (Redaction.RedactOriginal i expired (fromGregorian 2040 1 1))
    pure ()


-- | 12 か月と年度の締め、年度の締めの再開を含む履歴（取引はない）。
closingHistory :: IO History
closingHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ [1 :: Int .. 12] \m -> do
        let
            month = "2027-" <> T.justifyRight 2 '0' (T.show m)
        void $ commitWithAcks r ("close " <> T.unpack month) \acks e s ->
            closePeriod e s (ClosePeriodRequest month acks emptyCheckInputs)
    year <-
        responseYearClose <$> commitWithAcks r "close year" \acks e s ->
            closeYear e s (CloseYearRequest "FY2027" acks emptyCheckInputs)
    _ <- commit r "reopen year" \e s -> reopenClose e s (ReopenCloseRequest year "決算の修正")
    pure ()


-- | ドメインのコマンドを直接使う記録の識別子（ユースケースの識別子とは上位の語で分ける）。
mkId :: Word64 -> Id k
mkId n = Id (UUID.fromWords64 0x0198000000007000 (0x8000000000000000 + n))
