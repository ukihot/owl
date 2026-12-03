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
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Word (Word64)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Application.Command.Asset.DisposeAsset (disposeAsset)
import Owl.Application.Command.Asset.EstablishValuation (establishValuation)
import Owl.Application.Command.Asset.MarkAvailable (markAvailable)
import Owl.Application.Command.Asset.RegisterResource (registerResource)
import Owl.Application.Command.Asset.ReviseEstimate (reviseEstimate)
import Owl.Application.Command.Asset.RunDepreciation (runDepreciation)
import Owl.Application.Command.Book.ChangeBookSetting (changeBookSetting)
import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Command.Chart.AddAccount (addAccount)
import Owl.Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Owl.Application.Command.Chart.MoveAccount (moveAccount)
import Owl.Application.Command.Chart.ReactivateAccount (reactivateAccount)
import Owl.Application.Command.Chart.RenameAccount (renameAccount)
import Owl.Application.Command.Clearing.CancelClearing (cancelClearing)
import Owl.Application.Command.Clearing.CorrectClearing (correctClearing)
import Owl.Application.Command.Clearing.RecordClearing (recordClearing)
import Owl.Application.Command.Closing.ClosePeriod (closePeriod)
import Owl.Application.Command.Closing.CloseYear (closeYear)
import Owl.Application.Command.Closing.ReopenClose (reopenClose)
import Owl.Application.Command.Decision.ConfirmDecision (confirmDecision)
import Owl.Application.Command.Decision.ProposeDecision (proposeDecision)
import Owl.Application.Command.Decision.RecordDecision (recordDecision)
import Owl.Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Owl.Application.Command.Decision.WithdrawProposal (withdrawProposal)
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Command.Evidence.LinkEvidence (linkEvidence)
import Owl.Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Owl.Application.Command.Evidence.RevokeWaiver (revokeWaiver)
import Owl.Application.Command.Evidence.SupersedeEvidence (supersedeEvidence)
import Owl.Application.Command.Evidence.UnlinkEvidence (unlinkEvidence)
import Owl.Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Owl.Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Owl.Application.Command.Fact.ConfirmFact (confirmFact)
import Owl.Application.Command.Fact.DiscardDraftFact (discardDraftFact)
import Owl.Application.Command.Fact.EditDraftFact (editDraftFact)
import Owl.Application.Command.Fact.LinkFacts (linkFacts)
import Owl.Application.Command.Fact.RecordFact (recordFact)
import Owl.Application.Command.Fact.RecordObservedFact (recordObservedFact)
import Owl.Application.Command.Fact.RetractFact (retractFact)
import Owl.Application.Command.Fact.ReviseFact (reviseFact)
import Owl.Application.Command.Fact.RevokeFactLink (revokeFactLink)
import Owl.Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Owl.Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Owl.Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Owl.Application.Command.Ingestion.ImportStatement (importStatement)
import Owl.Application.Command.Ingestion.MarkDuplicate (markDuplicate)
import Owl.Application.Command.Ingestion.RejectCandidate (rejectCandidate)
import Owl.Application.Command.Ingestion.UnresolveObservation (unresolveObservation)
import Owl.Application.Command.Journal.AddJournalLine (addJournalLine)
import Owl.Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Owl.Application.Command.Journal.DiscardDraftJournal (discardDraftJournal)
import Owl.Application.Command.Journal.EditJournalHeader (editJournalHeader)
import Owl.Application.Command.Journal.EditJournalLine (editJournalLine)
import Owl.Application.Command.Journal.PostJournal (postJournal)
import Owl.Application.Command.Journal.RemoveJournalLine (removeJournalLine)
import Owl.Application.Command.Journal.ReverseJournal (reverseJournal)
import Owl.Application.Command.Period.AddFiscalYear (addFiscalYear)
import Owl.Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Owl.Application.Command.Reconciliation.ConfirmReconciliation (confirmReconciliation)
import Owl.Application.Command.Reconciliation.JustifyDifference (justifyDifference)
import Owl.Application.Command.Reconciliation.PairItems (pairItems)
import Owl.Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Owl.Application.Command.Reconciliation.UnpairItems (unpairItems)
import Owl.Application.Command.Reporting.FinalizeReport (finalizeReport)
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Asset.DisposeAsset
import Owl.Application.Port.Asset.MarkAvailable
import Owl.Application.Port.Asset.RegisterResource
import Owl.Application.Port.Asset.ReviseEstimate
import Owl.Application.Port.Asset.RunDepreciation
import Owl.Application.Port.Book.ChangeBookSetting
import Owl.Application.Port.Chart.AddAccount
import Owl.Application.Port.Chart.DeactivateAccount
import Owl.Application.Port.Chart.MoveAccount
import Owl.Application.Port.Chart.ReactivateAccount
import Owl.Application.Port.Chart.RenameAccount
import Owl.Application.Port.Clearing.CancelClearing
import Owl.Application.Port.Clearing.CorrectClearing
import Owl.Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Owl.Application.Port.Closing.ClosePeriod
import Owl.Application.Port.Closing.CloseYear
import Owl.Application.Port.Closing.ReopenClose
import Owl.Application.Port.Decision.ConfirmDecision
import Owl.Application.Port.Decision.ProposeDecision
import Owl.Application.Port.Decision.RecordDecision
import Owl.Application.Port.Decision.SupersedeDecision
import Owl.Application.Port.Decision.WithdrawProposal
import Owl.Application.Port.Evidence.LinkEvidence
import Owl.Application.Port.Evidence.RegisterEvidence
import Owl.Application.Port.Evidence.RevokeWaiver
import Owl.Application.Port.Evidence.SupersedeEvidence
import Owl.Application.Port.Evidence.UnlinkEvidence
import Owl.Application.Port.Evidence.WaiveEvidence
import Owl.Application.Port.Evidence.WithdrawEvidence
import Owl.Application.Port.Fact.ConfirmFact
import Owl.Application.Port.Fact.DiscardDraftFact
import Owl.Application.Port.Fact.EditDraftFact
import Owl.Application.Port.Fact.LinkFacts
import Owl.Application.Port.Fact.RecordFact
import Owl.Application.Port.Fact.RecordObservedFact
import Owl.Application.Port.Fact.RetractFact
import Owl.Application.Port.Fact.ReviseFact
import Owl.Application.Port.Fact.RevokeFactLink
import Owl.Application.Port.Ingestion.DefineImportProfile
import Owl.Application.Port.Ingestion.IdentifyObservation
import Owl.Application.Port.Ingestion.IgnoreObservation
import Owl.Application.Port.Ingestion.ImportStatement
import Owl.Application.Port.Ingestion.MarkDuplicate
import Owl.Application.Port.Ingestion.RejectCandidate
import Owl.Application.Port.Ingestion.UnresolveObservation
import Owl.Application.Port.Journal.AddJournalLine
import Owl.Application.Port.Journal.CreateDraftJournal
import Owl.Application.Port.Journal.DiscardDraftJournal
import Owl.Application.Port.Journal.EditJournalHeader
import Owl.Application.Port.Journal.EditJournalLine
import Owl.Application.Port.Journal.PostJournal
import Owl.Application.Port.Journal.RemoveJournalLine
import Owl.Application.Port.Journal.ReverseJournal
import Owl.Application.Port.Period.AddFiscalYear
import Owl.Application.Port.Policy.AdoptPolicyVersion
import Owl.Application.Port.Reconciliation.ConfirmReconciliation
import Owl.Application.Port.Reconciliation.JustifyDifference
import Owl.Application.Port.Reconciliation.PairItems
import Owl.Application.Port.Reconciliation.StartReconciliation
import Owl.Application.Port.Reconciliation.UnpairItems
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Resolve.Input
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book (BookError (..), BookState, TxHeader, emptyBookState, emptyCheckInputs)
import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Closing (ClosingError (..))
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Evidence (EvidenceKind (BankStatement), WaiverKind (..))
import Owl.Domain.Fact (FactKind (..), FactRelationKind (..), InitialFactStatus (..))
import Owl.Domain.Ingestion (RawRow (..))
import Owl.Domain.Policy (Treatment (..))
import Owl.Domain.Reconciliation (DifferenceKind (..))
import Owl.Domain.Reporting (ReportBasis (..), ReportKind (..))
import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Domain.Shared.Check (checkId)
import Support.AppFixtures
    ( bankProfile
    , capitalize
    , createRequest
    , draftRequest
    , evidenceRequest
    , payment
    , purchase
    , purchaseContent
    , resourceRequest
    , statementRequest
    , statementRows
    , valuationRequest
    )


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
line account side amount = LineRequest account side amount Nothing Nothing Nothing Nothing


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
    _ <- commit r "add fiscal year" \e s ->
        addFiscalYear e s (AddFiscalYearRequest (fromGregorian 2028 1 1) (fromGregorian 2028 12 31))
    _ <- commit r "adopt policy" \e s ->
        adoptPolicyVersion
            e
            s
            (AdoptPolicyVersionRequest (fromGregorian 2027 7 1) Nothing (Just 200000) "資産計上基準の見直し")

    -- 経済的事実
    discarded <-
        responseRecordedFact <$> commit r "record draft fact" \e s ->
            recordFact e s (RecordFactRequest purchaseContent AsDraft "請求書に基づき手入力")
    _ <- commit r "edit draft fact" \e s ->
        editDraftFact e s (EditDraftFactRequest discarded purchaseContent {fcAmount = 110000})
    _ <- commit r "discard draft fact" \e s -> discardDraftFact e s (DiscardDraftFactRequest discarded)
    equipment <-
        responseRecordedFact <$> commit r "record fact to confirm" \e s ->
            recordFact e s (RecordFactRequest purchaseContent AsDraft "請求書に基づき手入力")
    _ <- commit r "confirm fact" \e s -> confirmFact e s (ConfirmFactRequest equipment)
    revised <-
        responseRecordedFact <$> commit r "record fact to revise" \e s ->
            recordFact e s (RecordFactRequest purchaseContent {fcDescription = "別の購入"} AsConfirmed "手入力")
    _ <- commit r "revise fact" \e s ->
        reviseFact e s (ReviseFactRequest revised purchaseContent {fcAmount = 90000} "金額の誤り")
    factLink <-
        responseFactLink <$> commit r "link facts" \e s ->
            linkFacts e s (LinkFactsRequest revised equipment RelatedTo Nothing)
    _ <- commit r "revoke fact link" \e s -> revokeFactLink e s (RevokeFactLinkRequest factLink "関係の誤り")
    retracted <-
        responseRecordedFact <$> commit r "record fact to retract" \e s ->
            recordFact e s (RecordFactRequest purchaseContent AsConfirmed "手入力")
    _ <- commit r "retract fact" \e s -> retractFact e s (RetractFactRequest retracted "二重登録")

    -- 会計判断
    withdrawn <-
        responseProposedDecision <$> commit r "propose decision to withdraw" \e s ->
            proposeDecision e s (ProposeDecisionRequest (capitalize equipment))
    _ <- commit r "withdraw proposal" \e s -> withdrawProposal e s (WithdrawProposalRequest withdrawn "取下げ")
    proposal <-
        responseProposedDecision <$> commit r "propose decision" \e s ->
            proposeDecision e s (ProposeDecisionRequest (capitalize equipment))
    _ <- commit r "confirm decision" \e s ->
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
                    }
                "費用処理に変更"
                (Just (JournalRequest "消耗品として費用処理" False))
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
    mistaken <-
        responseEvidence <$> commit r "register mistaken" \e s -> registerEvidence e s (evidenceRequest 'd')
    _ <- commit r "withdraw evidence" \e s -> withdrawEvidence e s (WithdrawEvidenceRequest mistaken "誤登録")
    waiver <-
        responseWaiver <$> commit r "waive evidence" \e s ->
            waiveEvidence e s (WaiveEvidenceRequest (responseFact paid) NotRequired "銀行振込のため")
    _ <- commit r "revoke waiver" \e s -> revokeWaiver e s (RevokeWaiverRequest waiver "領収書を入手")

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
                (RecordFactRequest purchaseContent {fcKind = ResourceAcquisition} AsConfirmed "請求書に基づき手入力")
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
                                ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing (Just resource)
                                    :| [LineRequest "2012" Credit 100000 (Just "機材商事") Nothing Nothing Nothing]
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
    _ <- commit r "finalize report" \e s ->
        finalizeReport e s (FinalizeReportRequest TrialBalance (AsOf (fromGregorian 2027 3 31)) PostedOnly)
    january <-
        responseClose <$> commitWithAcks r "close january" \acks e s ->
            closePeriod e s (ClosePeriodRequest "2027-01" acks emptyCheckInputs)
    _ <- commit r "reopen january" \e s -> reopenClose e s (ReopenCloseRequest january "訂正のため再開")
    pure ()


-- | 12 か月と年度の締め、年度の締めの再開を含む履歴（取引はない）。
closingHistory :: IO History
closingHistory = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    for_ [1 :: Int .. 12] \m -> do
        let
            month = "2027-" <> T.justifyRight 2 '0' (T.pack (show m))
        void $ commitWithAcks r ("close " <> T.unpack month) \acks e s ->
            closePeriod e s (ClosePeriodRequest month acks emptyCheckInputs)
    year <-
        responseYearClose <$> commitWithAcks r "close year" \acks e s ->
            closeYear e s (CloseYearRequest "FY2027" acks emptyCheckInputs)
    _ <- commit r "reopen year" \e s -> reopenClose e s (ReopenCloseRequest year "決算の修正")
    pure ()
