module Domain.BookSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll)

import Domain.Book
import Domain.Event
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Money (Currency (JPY))
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures (dummyFounder)
import Support.Fixtures
import Support.LedgerFixtures (decisionId, draft, eid, fromDecision, line)

import Domain.Book.Account qualified as A
import Domain.Closing qualified as C
import Domain.Fact qualified as F
import Domain.Ledger.Journal qualified as J
import Domain.Master.Counterparty qualified as Cp
import Domain.Master.Office qualified as O
import Domain.Period.FiscalYear qualified as FY
import Domain.Policy qualified as P
import Domain.Reporting qualified as R
import Domain.Shared.Check qualified as Check


settings :: BookInput
settings = BookInput "OWL帳簿" (Entity "事業主" SoleProprietor) JPY "Asia/Tokyo"


ids :: [A.AccountId]
ids = map mkId [1000 ..]


office :: O.OfficeInput
office = O.OfficeInput "本店" (O.OfficeAddress Nothing ("東京都千代田区千代田1-1" :| [])) (day 2027 1 1)


create :: Day -> [A.AccountId] -> BookCommand
create yearStart accountIds =
    CreateBook
        (mkId 1000)
        settings
        (mkId 900)
        office
        yearStart
        (day 2027 12 31)
        accountIds
        (mkId 800)
        dummyFounder


start :: BookCommand
start = create (day 2027 1 1) ids


withBook :: (BookState -> Expectation) -> Expectation
withBook verify = case decide start emptyBookState of
    Left errors -> expectationFailure ("initialization rejected: " <> show errors)
    Right events -> verify (foldl' applyEvent emptyBookState events)


withTransaction :: Int -> BookCommand -> BookState -> (BookState -> Expectation) -> Expectation
withTransaction n command state verify =
    case decide command state of
        Right (event : events) ->
            let
                header =
                    TxHeader
                        (mkId 1000)
                        (mkId n)
                        (maybe Genesis Follows (bookHead state))
                        (declaredUser "owner")
                        (UTCTime (day 2027 1 10) 0)
            in
                either (expectationFailure . show) verify (applyTransaction header (event :| events) state)
        result -> expectationFailure ("missing transaction events: " <> show result)


spec :: Spec
spec = do
    describe "B1 FR-BOOK-001 FR-BOOK-002 帳簿の初期化" $ do
        it "initializes chart, fiscal year and default policy atomically" $
            withBook $ \state -> do
                bookId <$> bookIdentity state `shouldBe` Just (mkId 1000)
                bookContents <$> bookIdentity state `shouldBe` Just settings
                FY.findFirstDay (bookYears state) `shouldBe` Just (day 2027 1 1)
                length (A.findAllAccounts (bookChart state)) `shouldSatisfy` (> 60)
                fmap A.reconcilable (A.findAccountByCode "1012" (bookChart state)) `shouldBe` Just True
                fmap A.openItem (A.findAccountByCode "2012" (bookChart state)) `shouldBe` Just True
                fmap A.contra (A.findAccountByCode "1119" (bookChart state)) `shouldBe` Just True
                fmap P.versionContent (P.applicablePolicy (day 2027 1 1) (bookPolicies state))
                    `shouldBe` Just P.defaultPolicyContent
                decide start state `shouldRejectWith` BookAlreadyCreated
        it "returns no initialization events for a missing id supply or invalid fiscal year" $ do
            decide (create (day 2027 1 1) []) emptyBookState
                `shouldRejectWith` InsufficientStandardAccountIds
            decide (create (day 2027 1 2) ids) emptyBookState
                `shouldRejectWith` BookPeriodError FY.StartNotMonthStart
            decide (ChangeBookSetting (RenameBook "other") why) emptyBookState `shouldBe` Left [BookNotCreated]
        it "replays one book's transaction chain and rejects a foreign transaction before applying events" $
            case decide start emptyBookState of
                Right (event : events) -> do
                    let
                        header = TxHeader (mkId 1000) (mkId 1001) Genesis (declaredUser "owner") (UTCTime (day 2027 1 1) 0)
                    case applyTransaction header (event :| events) emptyBookState of
                        Left err -> expectationFailure (show err)
                        Right state -> do
                            bookHead state `shouldBe` Just (mkId 1001)
                            let
                                wrongBook = header {txBook = mkId 3000, txId = mkId 1002, txLink = Follows (mkId 1001)}
                            applyTransaction wrongBook (event :| events) state
                                `shouldBe` Left (ForeignTransaction (mkId 1000) (mkId 3000))
                            applyTransaction header (event :| events) state `shouldBe` Left (DuplicateTransaction (mkId 1001))
                result -> expectationFailure ("missing initialization events: " <> show result)
    describe "B4 FR-MST-001 初回拠点" $ do
        it "B4 帳簿作成と同じ判断で初回拠点を主たる拠点として登録する" $
            withBook $ \state ->
                fmap O.officeId (O.findPrimaryOffice (bookOffices state)) `shouldBe` Just (mkId 900)
        it "B4 初回拠点の誤りで帳簿を作らない" $
            decide
                ( CreateBook
                    (mkId 1000)
                    settings
                    (mkId 900)
                    office {O.officeName = ""}
                    (day 2027 1 1)
                    (day 2027 12 31)
                    ids
                    (mkId 800)
                    dummyFounder
                )
                emptyBookState
                `shouldRejectWith` BookOfficeError O.BlankOfficeName
        it "MS1 拠点の操作は帳簿のコマンドとして判断する" $
            withBook $ \state ->
                withTransaction 2 (WriteOffice (O.RegisterOffice (mkId 901) office {O.officeName = "支店"})) state $ \next ->
                    decide (WriteOffice (O.CloseOffice (mkId 900) (day 2027 6 30) Nothing (reason "x"))) next
                        `shouldRejectWith` BookOfficeError (O.InvalidPrimaryOffice O.SuccessorRequired)
        it "CHK-MST-01 正常な帳簿では拠点の検査が通る" $
            withBook $ \state ->
                [Check.checkStatus c | c <- checkBook emptyCheckInputs state, Check.checkId c == "CHK-MST-01"]
                    `shouldBe` [Check.Passed]
        it "CHK-MST-01 読み込んだ状態で主たる拠点が二つあれば、両方を示して Error にする" $
            withBook $ \state -> do
                let
                    broken = applyEvent state (OfficeEvent (O.OfficeRegistered (mkId 901) office True))
                [ (Check.checkStatus c, Check.checkFindings c)
                  | c <- checkBook emptyCheckInputs broken
                  , Check.checkId c == "CHK-MST-01"
                  ]
                    `shouldBe` [(Check.Error, [Check.Finding [RefOffice (mkId 900), RefOffice (mkId 901)]])]
    describe "CHK-MST-02 CHK-MST-03 読込後のマスタ参照の検査（MS4 MS5 A8）" $ do
        let
            party = mkId 950 :: Cp.CounterpartyId
            sub1 = mkId 951 :: A.SubaccountId
            sub2 = mkId 952 :: A.SubaccountId
            statusOf checkId state =
                [ (Check.checkStatus c, Check.checkFindings c)
                | c <- checkBook emptyCheckInputs state
                , Check.checkId c == checkId
                ]
            -- 仮の状態（取引先・補助科目を登録した状態）で判断したイベントを、登録のない状態に適用する。
            -- 受信・復元したデータの不整合を模す。正しい decide の結果だけからは生じない
            judgedIn setup commands state =
                foldl' applyEvent state (concat (snd (foldl' step (foldl' applyEvent state setup, []) commands)))
            step (s, acc) command = case decide command s of
                Right events -> (foldl' applyEvent s events, acc <> [events])
                Left _ -> (s, acc)
            registered = [CounterpartyEvent (Cp.CounterpartyRegistered party supplierInput)]
            eventsOf command state = either (const []) id (decide command state)
            accountOf code state = maybe (mkId 0) A.accountId (A.findAccountByCode code (bookChart state))
            postedSale state lineOf =
                [ WriteJournal
                    ( J.CreateDraft
                        (eid 1)
                        ( draft
                            (day 2027 1 10)
                            "売上"
                            [lineOf (line (accountOf "1012" state) A.Debit 1000), line (accountOf "4001" state) A.Credit 1000]
                        )
                    )
                , WriteJournal (J.Post (eid 1) [])
                ]
        it "CHK-MST-02 CHK-MST-03 正常な帳簿では検査が通る" $
            withBook $ \state -> do
                map fst (statusOf "CHK-MST-02" state) `shouldBe` [Check.Passed]
                map fst (statusOf "CHK-MST-03" state) `shouldBe` [Check.Passed]
        it "CHK-MST-02 確定仕訳の明細が未登録の取引先を参照していれば、明細と取引先を示して Error にする" $
            withBook $ \state ->
                statusOf
                    "CHK-MST-02"
                    (judgedIn registered (postedSale state \l -> l {J.liCounterparty = Just party}) state)
                    `shouldBe` [(Check.Error, [Check.Finding [RefLine (J.LineId (eid 1) 1), RefCounterparty party]])]
        it "CHK-MST-02 事実が未登録の取引先を参照していれば Error にする" $
            withBook $ \state ->
                statusOf
                    "CHK-MST-02"
                    ( judgedIn
                        registered
                        [ WriteFact
                            ( F.RecordFact
                                (F.KnowledgeInput (day 2027 1 10) Nothing)
                                (mkId 960)
                                F.AsConfirmed
                                (F.Manual why)
                                ( F.FactContent
                                    F.Purchase
                                    (F.FactDates (day 2027 1 10) Nothing Nothing Nothing Nothing)
                                    "x"
                                    (Just party)
                                    (yen 1)
                                    []
                                    Nothing
                                )
                            )
                        ]
                        state
                    )
                    `shouldBe` [(Check.Error, [Check.Finding [RefFact (mkId 960), RefCounterparty party]])]
        it "CHK-MST-02 確定仕訳の明細の補助科目が親の科目にないとき Error にする" $
            withBook $ \state -> do
                let
                    added = eventsOf (WriteAccount (A.AddSubaccount (accountOf "1012" state) sub1 "01" "みずほ銀行")) state
                statusOf "CHK-MST-02" (judgedIn added (postedSale state \l -> l {J.liSubaccount = Just sub1}) state)
                    `shouldBe` [(Check.Error, [Check.Finding [RefLine (J.LineId (eid 1) 1), RefSubaccount sub1]])]
        it "CHK-MST-03 同じ勘定科目の補助科目コードの重複を、両方を示して Error にする" $
            withBook $ \state -> do
                let
                    bankAccount = accountOf "1012" state
                    -- それぞれ別の端末で判断した補助科目の追加を、同じ状態に適用する
                    first = eventsOf (WriteAccount (A.AddSubaccount bankAccount sub1 "01" "みずほ銀行")) state
                    second = eventsOf (WriteAccount (A.AddSubaccount bankAccount sub2 "01" "三井住友銀行")) state
                statusOf "CHK-MST-03" (foldl' applyEvent state (first <> second))
                    `shouldBe` [(Check.Error, [Check.Finding [RefSubaccount sub1, RefSubaccount sub2]])]

    describe "B3 FR-BOOK-003 設定の変更履歴" $ do
        it "records old and new settings with the reason and leaves independent aggregates untouched" $
            withBook $ \state ->
                case decide (ChangeBookSetting (RenameBook "更新") (reason "名称を整理")) state of
                    Right [BookEvent event] -> do
                        settingChange event `shouldBe` Just (RenameBook "OWL帳簿", RenameBook "更新", reason "名称を整理")
                        let
                            changed = applyEvent state (BookEvent event)
                        fmap (bookName . bookContents) (bookIdentity changed) `shouldBe` Just "更新"
                        bookChart changed `shouldBe` bookChart state
                        bookPolicies changed `shouldBe` bookPolicies state
                    result -> expectationFailure ("missing settings event: " <> show result)
        it "covers accepted and rejected names" $
            checkCoverage $
                forAll (elements [(True, "更新帳簿"), (False, " \t")]) $ \(valid, name) ->
                    cover 40 valid "named" $
                        cover 40 (not valid) "empty" $
                            withBook $ \state ->
                                case decide (ChangeBookSetting (RenameBook name) why) state of
                                    Right [BookEvent _] -> valid `shouldBe` True
                                    Left [BookSettingError EmptyBookName] -> valid `shouldBe` False
                                    result -> expectationFailure ("unexpected result: " <> show result)
    describe "D7 FR-DEC-007 FR-JNL-010 帳簿側の横断検証" $ do
        it "does not let direct journal commands bypass decision confirmation" $
            withBook $ \state ->
                decide
                    (WriteJournal (J.CreateDraft (eid 1) (fromDecision 1 "dec:1:1" (draft (day 2027 1 2) "仕入" []))))
                    state
                    `shouldBe` Left [JournalDecisionUnavailable (decisionId 1)]
        it "records a fact through the same replayable domain event stream" $
            withBook $ \state -> do
                let
                    fact =
                        F.FactContent
                            F.Purchase
                            (F.FactDates (day 2027 1 2) Nothing Nothing Nothing Nothing)
                            "仕入"
                            Nothing
                            (yen 300)
                            []
                            Nothing
                let
                    i = mkId 1001
                case decide
                    ( WriteFact
                        (F.RecordFact (F.KnowledgeInput (day 2027 4 12) Nothing) i F.AsConfirmed (F.Manual why) fact)
                    )
                    state of
                    Right events@[FactEvent (F.FactRecorded _)] ->
                        fmap
                            (F.revisionContent . F.currentRevision)
                            (F.findFact i (bookFacts (foldl' applyEvent state events)))
                            `shouldBe` Just fact
                    result -> expectationFailure ("missing fact event: " <> show result)

    describe "FR-CLS-011 FR-CLS-016 FR-RPT-016 帳簿での締め"
        $ it
            "uses live readiness, persists reports and prevents posting and policy adoption in the closed month"
        $ withTransaction 1001 start emptyBookState
        $ \initialized ->
            case ( A.findAccountByCode "1012" (bookChart initialized)
                 , A.findAccountByCode "4001" (bookChart initialized)
                 , mkDateRange (day 2027 1 1) (day 2027 1 31)
                 ) of
                (Just cash, Just revenue, Just range) -> do
                    let
                        date = day 2027 1 10
                    let
                        draftEntry i =
                            WriteJournal
                                ( J.CreateDraft
                                    i
                                    (draft date "売上" [line (A.accountId cash) A.Debit 1000, line (A.accountId revenue) A.Credit 1000])
                                )
                    let
                        period = FY.PeriodId "2027-01"
                    let
                        reportIds = C.CloseReportIds (mkId 1101) (mkId 1102) (mkId 1103)
                    let
                        close acks = WriteClosing emptyCheckInputs (C.ClosePeriod (mkId 1100) period reportIds acks)
                    withTransaction 1002 (draftEntry (eid 1)) initialized $ \withDraft -> do
                        decide (close []) withDraft
                            `shouldSatisfy` ( \case
                                                Left [BookClosingError (C.CloseBlocked checks)] -> "CHK-JNL-01" `elem` map Check.checkId checks
                                                _ -> False
                                            )
                        withTransaction 1003 (WriteJournal (J.Post (eid 1) [])) withDraft $ \posted -> do
                            let
                                acks =
                                    [ C.Ack (Check.checkId result) why
                                    | result <- readiness emptyCheckInputs range posted
                                    , Check.requiresAcknowledgement (Check.checkStatus result)
                                    ]
                            acks `shouldContain` [C.Ack "CHK-EVD-03" why]
                            withTransaction 1004 (close acks) posted $ \closed -> do
                                fmap R.finalizedKind (R.findReport (mkId 1102) (bookReports closed)) `shouldBe` Just R.BalanceSheet
                                withTransaction 1005 (draftEntry (eid 2)) closed $ \next ->
                                    decide (WriteJournal (J.Post (eid 2) [])) next
                                        `shouldRejectWith` BookJournalError (J.PeriodClosed period)
                                decide
                                    (AdoptPolicy (P.AdoptPolicyVersion P.defaultPolicyId P.defaultPolicyContent (day 2027 1 20) why))
                                    closed
                                    `shouldRejectWith` BookPolicyError (P.PolicyDateInClosedPeriod (day 2027 1 31))
                _ -> expectationFailure "missing account or report range"
