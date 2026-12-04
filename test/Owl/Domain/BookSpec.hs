module Owl.Domain.BookSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll)

import Owl.Domain.Book
import Owl.Domain.Event
import Owl.Domain.Shared.Actor (Actor (User))
import Owl.Domain.Shared.DateRange (mkDateRange)
import Owl.Domain.Shared.Money (Currency (JPY))
import Support.Fixtures
import Support.LedgerFixtures (decisionId, draft, eid, fromDecision, line)

import Owl.Domain.Book.Account qualified as A
import Owl.Domain.Closing qualified as C
import Owl.Domain.Fact qualified as F
import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Period.FiscalYear qualified as FY
import Owl.Domain.Policy qualified as P
import Owl.Domain.Reporting qualified as R
import Owl.Domain.Shared.Check qualified as Check


settings :: BookInput
settings = BookInput "OWL帳簿" (Entity "事業主" SoleProprietor) JPY "Asia/Tokyo"


ids :: [A.AccountId]
ids = map mkId [1000 ..]


start :: BookCommand
start = CreateBook (mkId 1000) settings (day 2027 1 1) (day 2027 12 31) ids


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
                        (User "owner")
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
            decide (CreateBook (mkId 1000) settings (day 2027 1 1) (day 2027 12 31) []) emptyBookState
                `shouldRejectWith` InsufficientStandardAccountIds
            decide (CreateBook (mkId 1000) settings (day 2027 1 2) (day 2027 12 31) ids) emptyBookState
                `shouldRejectWith` BookPeriodError FY.StartNotMonthStart
            decide (ChangeBookSetting (RenameBook "other") why) emptyBookState `shouldBe` Left [BookNotCreated]
        it "replays one book's transaction chain and rejects a foreign transaction before applying events" $
            case decide start emptyBookState of
                Right (event : events) -> do
                    let
                        header = TxHeader (mkId 1000) (mkId 1001) Genesis (User "owner") (UTCTime (day 2027 1 1) 0)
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
