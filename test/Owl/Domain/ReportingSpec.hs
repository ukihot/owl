module Owl.Domain.ReportingSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day)
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, elements, forAll)

import Data.Text qualified as T

import Owl.Domain.Book.Account (AccountCommand (..), ChartState, Side (..))
import Owl.Domain.Decision (DecisionId, PeriodEffect (..))
import Owl.Domain.Reporting
import Owl.Domain.Shared.ContentHash (parseContentHash)
import Owl.Domain.Shared.DateRange (mkDateRange)
import Owl.Domain.Shared.Id (LineId (..), PolicyRef (..), defaultPolicyId)
import Owl.Domain.Shared.Money (minor)
import Support.Fixtures
import Support.LedgerFixtures (ctxOpen, draft, eid, fy2027, givenWith, line, posted)

import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Period.FiscalYear qualified as FY


closeDate :: Day
closeDate = day 2027 2 28


snapshot :: J.LedgerState -> ReportContext
snapshot ledger = ReportContext stdChart ledger fy2027 (mkId 1101) []


specFor :: ReportKind -> ReportRange -> ReportBasis -> ReportSpec
specFor kind range basis = ReportSpec kind range basis (mkId 1101) 1


sampleLedger :: Integer -> J.LedgerState
sampleLedger amount =
    givenWith unrestricted $
        posted (eid 111) (draft (day 2026 12 16) "前年度売上" [line bank Debit 1000, line sales Credit 1000])
            <> posted (eid 112) (draft (day 2027 2 6) "当期売上" [line bank Debit amount, line sales Credit amount])
            <> posted (eid 113) (draft (day 2027 2 12) "当期費用" [line supplies Debit 150, line bank Credit 150])
            <> [J.CreateDraft (eid 114) (draft (day 2027 2 20) "下書き" [line bank Debit 80, line sales Credit 80])]
    where
        unrestricted = ctxOpen {J.findPeriodOf = const (FY.InPeriod (FY.PeriodId "2027-02") FY.Open)}


spec :: Spec
spec = do
    describe "FR-RPT-003 FR-RPT-004 FR-RPT-005 FR-RPT-012 FR-TRC-021 P-09" $ do
        it "calculates the balance sheet with prior and current earnings and traceable signed contributions" $ do
            let
                context = snapshot (sampleLedger 500)
            case report context (specFor BalanceSheet (AsOfDay closeDate) PostedOnly) of
                Left err -> expectationFailure (show err)
                Right statement -> do
                    let
                        figures = statementFigures statement
                    map (minor . figureAmount) figures `shouldBe` [1350, 0, 1350]
                    let
                        equity = [child | figure <- figures, figureKey figure == "account:3", child <- figureChildren figure]
                    let
                        retained = [f | f <- equity, figureKey f == "retained-earnings"]
                    map figureContributions retained `shouldBe` [[(LineId (eid 111) 2, yen 1000)]]
                    let
                        profit = [f | f <- equity, figureKey f == "current-profit"]
                    map figureAmount profit `shouldBe` [yen 350]
        it "labels draft-inclusive trials and preserves debit and credit totals" $
            case report (snapshot (sampleLedger 500)) (specFor TrialBalance (AsOfDay closeDate) IncludingDrafts) of
                Left err -> expectationFailure (show err)
                Right statement -> do
                    statementStatus statement `shouldBe` IncludesDrafts
                    let
                        figures = statementFigures statement
                    sum (map (minor . figureDebit) figures) `shouldBe` 1730
                    sum (map (minor . figureCredit) figures) `shouldBe` 1730
        it "computes income only within the requested dates" $
            case mkDateRange (day 2027 2 1) closeDate of
                Nothing -> expectationFailure "invalid range"
                Just range ->
                    fmap
                        (map (minor . figureAmount) . statementFigures)
                        (report (snapshot (sampleLedger 500)) (specFor IncomeStatement (During range) PostedOnly))
                        `shouldBe` Right [500, 150, 350]
        it "keeps the balance sheet equation for both profits and losses" $
            checkCoverage $
                forAll (chooseInteger (1, 299)) $ \amount ->
                    cover 40 (amount >= 150) "non-negative outcome" $
                        cover 40 (amount < 150) "loss" $
                            case report (snapshot (sampleLedger amount)) (specFor BalanceSheet (AsOfDay closeDate) PostedOnly) of
                                Right statement -> case map figureAmount (statementFigures statement) of
                                    [assets, liabilities, equity] -> minor assets == minor liabilities + minor equity
                                    _ -> False
                                Left _ -> False
    describe "FR-RPT-016 FR-RPT-017 確定報告と再現" $ do
        it "RV1 RV4 RV7 freezes notes, title and replacement lineage and protects issued editions" $ do
            let
                context = snapshot (sampleLedger 500)
                specification = specFor BalanceSheet (AsOfDay closeDate) PostedOnly
                first = mkId 1110
                second = mkId 1111
                edition = ReportEdition "貸借対照表" ["訂正注記"] (Replaces first why)
            case finalize context first specification emptyReports of
                Right (NewReport e@(ReportFinalized original)) -> do
                    let
                        saved = applyEvent emptyReports e
                        replace = finalizeEdition context second specification edition
                    case replace saved of
                        Right (NewReport replacement@(ReportFinalized revised)) -> do
                            let
                                both = applyEvent saved replacement
                            findReport first both `shouldBe` Just original
                            finalizedEdition revised `shouldBe` edition
                            finalizedDigest revised `shouldNotBe` finalizedDigest original
                            verifyReport context revised `shouldBe` Right Reproduced
                            replace both `shouldBe` Right (ExistingReport second)
                        other -> expectationFailure (show other)
                    case do
                        a <- approveReport first closeDate saved
                        let
                            approved = applyEvent saved a
                        delivery <- issueReport first (Issuance closeDate Delivery "所有者" Nothing Nothing) approved
                        replace (applyEvent approved delivery) of
                        Left (IssuedReportCannotBeReplaced i) -> i `shouldBe` first
                        other -> expectationFailure (show other)
                other -> expectationFailure (show other)
        it
            "AC-070 RV1 RV2 RV3 FR-RPT-019 FR-RPT-020 records approval and each delivery against the frozen report"
            $ do
                let
                    context = snapshot (sampleLedger 500)
                    i = mkId 1110
                    early = day 2027 2 27
                    first = Issuance closeDate Submission "提出先" (Just "受付-1") Nothing
                    second = Issuance (day 2027 3 1) Delivery "所有者" Nothing (Just "写し")
                approveReport i closeDate emptyReports `shouldBe` Left (ReportNotFound i)
                case finalize context i (specFor TrialBalance (AsOfDay closeDate) PostedOnly) emptyReports of
                    Right (NewReport event@(ReportFinalized saved)) -> do
                        let
                            stored = applyEvent emptyReports event
                        approveReport i early stored `shouldBe` Left ApprovalBeforePeriodEnd
                        issueReport i first stored `shouldBe` Left (ReportNotApproved i)
                        case approveReport i closeDate stored of
                            Right approval -> do
                                let
                                    approved = applyEvent stored approval
                                approveReport i closeDate approved `shouldBe` Left (ReportAlreadyApproved i)
                                issueReport i first {issuedOn = early} approved `shouldBe` Left IssueBeforeApproval
                                issueReport i first {recipient = " "} approved `shouldBe` Left EmptyIssueRecipient
                                case do
                                    e <- issueReport i first approved
                                    let
                                        once = applyEvent approved e
                                    e' <- issueReport i second once
                                    pure (findReport i (applyEvent once e')) of
                                    Right (Just issued) -> do
                                        approvedOn issued `shouldBe` Just closeDate
                                        issuances issued `shouldBe` [first, second]
                                        finalizedStatement issued `shouldBe` finalizedStatement saved
                                        finalizedDigest issued `shouldBe` finalizedDigest saved
                                    result -> expectationFailure (show result)
                            result -> expectationFailure (show result)
                    result -> expectationFailure (show result)
        it "preserves the snapshot and digest and returns the existing report for a repeated specification" $ do
            let
                context = snapshot (sampleLedger 500)
            let
                specification = specFor BalanceSheet (AsOfDay closeDate) PostedOnly
            let
                i = mkId 1110
            case finalize context i specification emptyReports of
                Right (NewReport event@(ReportFinalized saved)) -> do
                    let
                        stored = applyEvent emptyReports event
                    findReport i stored `shouldBe` Just saved
                    parseContentHash "f75d483ab689e7c5b681507005ec17e19bbe001f1363e7e5d45afda1e983a357"
                        `shouldBe` Just (finalizedDigest saved)
                    statementStatus (finalizedStatement saved) `shouldBe` Final
                    finalize context (mkId 1111) specification stored `shouldBe` Right (ExistingReport i)
                    verifyReport context saved `shouldBe` Right Reproduced
                    verifyReport (snapshot (sampleLedger 501)) saved `shouldBe` Right FiguresDiffer
                result -> expectationFailure ("expected finalized report: " <> show result)
        it "rejects draft inclusions and a different base transaction" $ do
            let
                context = snapshot (sampleLedger 500)
            finalize context (mkId 1110) (specFor TrialBalance (AsOfDay closeDate) IncludingDrafts) emptyReports
                `shouldBe` Left ReportContainsDrafts
            finalize
                context
                (mkId 1110)
                (ReportSpec TrialBalance (AsOfDay closeDate) PostedOnly (mkId 999) 1)
                emptyReports
                `shouldBe` Left ReportBasisMismatch
    describe "FR-RPT-023〜026 RV5 RV7 修正した報告版" $ do
        it "FR-RPT-023 restates an issued balance sheet from its frozen figures and the period effects" $
            withIssued (specFor BalanceSheet (AsOfDay closeDate) PostedOnly) $ \issued state ->
                case amendReport (amending stdChart [(decision31, priorEffects)]) amendedId (restates issued) state of
                    Right (NewReport event@(ReportFinalized restated)) -> do
                        map (minor . figureAmount) (statementFigures (finalizedStatement restated))
                            `shouldBe` [1350, 100, 1250]
                        let
                            lines' = allFigures (statementFigures (finalizedStatement restated))
                        [figureEffects f | f <- lines', figureKey f == "retained-earnings"]
                            `shouldBe` [[(decision31, yen (-100))]]
                        [figureAmount f | f <- lines', figureKey f == "retained-earnings"] `shouldBe` [yen 900]
                        [figureEffects f | f <- lines', figureAccount f == Just payable]
                            `shouldBe` [[(decision31, yen 100)]]
                        [figureContributions f | f <- lines', figureKey f == "retained-earnings"]
                            `shouldBe` [[(LineId (eid 111) 2, yen 1000)]]
                        finalizedSpec restated `shouldBe` finalizedSpec issued
                        finalizedDigest restated `shouldNotBe` finalizedDigest issued
                        let
                            stored = applyEvent state event
                        findReport (finalizedId issued) stored `shouldBe` Just issued
                        verifyReport (snapshot (sampleLedger 500)) restated `shouldBe` Right Reproduced
                        amendReport (amending stdChart [(decision31, priorEffects)]) (mkId 1121) (restates issued) stored
                            `shouldBe` Right (ExistingReport amendedId)
                    other -> expectationFailure (show other)
        it "FR-RPT-024 applies effects of the report's own year to an income statement and its net profit" $
            case mkDateRange (day 2027 2 1) closeDate of
                Nothing -> expectationFailure "invalid range"
                Just range ->
                    withIssued (specFor IncomeStatement (During range) PostedOnly) $ \issued state ->
                        let
                            edition =
                                ReportEdition
                                    "損益計算書（遡及適用）"
                                    []
                                    (RetrospectivelyApplies (finalizedId issued) policy (decision31 :| []))
                            effects =
                                [
                                    ( decision31
                                    , priorEffects
                                        <> [PeriodEffect (fy 2027) sales (yen (-50)) Nothing, PeriodEffect (fy 2027) bank (yen 50) Nothing]
                                    )
                                ]
                        in
                            fmap
                                (\case NewReport (ReportFinalized r) -> map (minor . figureAmount) (figuresOf r); _ -> [])
                                (amendReport (amending stdChart effects) amendedId edition state)
                                `shouldBe` Right [550, 150, 400]
        it
            "RV5 rejects amending an edition that has not been issued, an unknown one and a non-amending lineage"
            $ do
                let
                    context = snapshot (sampleLedger 500)
                    specification = specFor BalanceSheet (AsOfDay closeDate) PostedOnly
                case finalize context (mkId 1110) specification emptyReports of
                    Right (NewReport event@(ReportFinalized saved)) -> do
                        let
                            stored = applyEvent emptyReports event
                            amend = amendReport (amending stdChart [(decision31, priorEffects)]) amendedId
                        amend (restates saved) stored `shouldBe` Left (AmendedReportNotIssued (mkId 1110))
                        case approveReport (mkId 1110) closeDate stored of
                            Right approval ->
                                amend (restates saved) (applyEvent stored approval)
                                    `shouldBe` Left (AmendedReportNotIssued (mkId 1110))
                            other -> expectationFailure (show other)
                        amend (ReportEdition "x" [] (Restates (mkId 999) (decision31 :| []))) stored
                            `shouldBe` Left (ReportNotFound (mkId 999))
                        amend (ReportEdition "x" [] Original) stored `shouldBe` Left LineageMismatch
                        amend (ReportEdition "x" [] (Replaces (mkId 1110) why)) stored `shouldBe` Left LineageMismatch
                        finalizeEdition context amendedId specification (restates saved) stored
                            `shouldBe` Left LineageMismatch
                    other -> expectationFailure (show other)
        it "rejects effects on accounts missing from the chart or from the frozen report" $
            withIssued (specFor TrialBalance (AsOfDay closeDate) PostedOnly) $ \issued state -> do
                let
                    newAccount = aid 1099
                    grown = chartFrom (standardChart <> [AddAccount newAccount (leaf "1099" cashGroup)])
                    effectOn account = [(decision31, [PeriodEffect (fy 2026) account (yen 10) Nothing])]
                amendReport (amending stdChart (effectOn (aid 9999))) amendedId (restates issued) state
                    `shouldBe` Left (ReportUnknownAccounts [aid 9999])
                amendReport (amending grown (effectOn newAccount)) amendedId (restates issued) state
                    `shouldBe` Left (RestatedLinesMissing [AccountLine newAccount])
        it "FR-RPT-025 reclassifies an issued trial balance under the current chart without changing totals" $
            withIssued (specFor TrialBalance (AsOfDay closeDate) PostedOnly) $ \issued state -> do
                let
                    moved = chartFrom (standardChart <> [MoveAccount supplies expensesRoot why])
                    edition = ReportEdition "試算表（組替え）" [] (Reclassifies (finalizedId issued) why)
                case amendReport (amending moved []) amendedId edition state of
                    Right (NewReport (ReportFinalized reclassified)) -> do
                        let
                            figures = figuresOf reclassified
                            expenses = [f | f <- figures, figureAccount f == Just expensesRoot]
                        map figureAmount figures `shouldBe` map figureAmount (figuresOf issued)
                        [(figureAccount c, minor (figureAmount c)) | f <- expenses, c <- figureChildren f]
                            `shouldBe` [(Just sgaGroup, 0), (Just supplies, 150)]
                    other -> expectationFailure (show other)
        it "FR-RPT-025 keeps every root total and contribution across chart moves and renames"
            $ checkCoverage
            $ forAll
                ((,) <$> chooseInteger (1, 999) <*> elements [Nothing, Just moveSupplies, Just renameSupplies])
            $ \(amount, change) ->
                cover 25 (change == Nothing) "same chart" $
                    cover 25 (change == Just moveSupplies) "moved" $
                        cover 25 (change == Just renameSupplies) "renamed" $
                            case issuedFrom (sampleLedger amount) (specFor TrialBalance (AsOfDay closeDate) PostedOnly) of
                                Right (issued, state) ->
                                    case amendReport
                                        (amending (chartFrom (standardChart <> foldMap pure change)) [])
                                        amendedId
                                        (ReportEdition "組替え" [] (Reclassifies (finalizedId issued) why))
                                        state of
                                        Right (NewReport (ReportFinalized reclassified)) ->
                                            map figureAmount (figuresOf reclassified) == map figureAmount (figuresOf issued)
                                                && map figureDebit (figuresOf reclassified) == map figureDebit (figuresOf issued)
                                                && concatMap figureContributions (figuresOf reclassified)
                                                    == concatMap figureContributions (figuresOf issued)
                                        _ -> False
                                Left _ -> False
    where
        amendedId = mkId 1120
        decision31 = mkId 31
        policy = PolicyRef defaultPolicyId 2
        priorEffects =
            [ PeriodEffect (fy 2026) supplies (yen 100) Nothing
            , PeriodEffect (fy 2026) payable (yen (-100)) Nothing
            ]
        restates issued = ReportEdition "貸借対照表（修正再表示）" ["過年度の計上漏れ"] (Restates (finalizedId issued) (decision31 :| []))
        moveSupplies = MoveAccount supplies expensesRoot why
        renameSupplies = RenameAccount supplies "5999" "消耗品費" why
        figuresOf = statementFigures . finalizedStatement
        allFigures = concatMap (\f -> f : allFigures (figureChildren f))
        withIssued specification check = case issuedFrom (sampleLedger 500) specification of
            Right (issued, state) -> check issued state
            Left err -> expectationFailure (show err)


issuedFrom :: J.LedgerState -> ReportSpec -> Either ReportError (FinalizedReport, ReportState)
issuedFrom ledger specification = do
    finalization <- finalize (snapshot ledger) (mkId 1110) specification emptyReports
    case finalization of
        NewReport event@(ReportFinalized saved) -> do
            let
                stored = applyEvent emptyReports event
            approval <- approveReport (mkId 1110) closeDate stored
            let
                approved = applyEvent stored approval
            delivery <- issueReport (mkId 1110) (Issuance closeDate Submission "提出先" Nothing Nothing) approved
            let
                issued = applyEvent approved delivery
            pure (fromMaybe saved (findReport (mkId 1110) issued), issued)
        other -> Left (ReportNotFound (finalizedIdOf other))
    where
        finalizedIdOf = \case
            ExistingReport i -> i
            NewReport _ -> mkId 1110


twoYears :: FY.FiscalYearState
twoYears = foldl' add FY.emptyYears [(day y 1 1, day y 12 31) | y <- [2026, 2027]]
    where
        add state (from, to) = either (error . show) (FY.applyEvent state) (FY.decide (FY.AddFiscalYear from to) state)


fy :: Integer -> FY.FiscalYearId
fy n = case [FY.fiscalYearId y | y <- FY.fiscalYears twoYears, FY.yearStart y == day n 1 1] of
    i : _ -> i
    [] -> FY.FiscalYearId ("missing " <> T.show n)


amending :: ChartState -> [(DecisionId, [PeriodEffect])] -> AmendContext
amending chart effects = AmendContext chart twoYears [(d, e) | (d, es) <- effects, e <- es]
