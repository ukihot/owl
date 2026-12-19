{- | 外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体を、範囲と科目・取引先のフィルタ付きで
構造化された値として取り出せること、金額が最小通貨単位の文字列であること、
外部形式で落ちる情報が欠落として明示されることを検証する。
-}
module Query.ExportSpec (spec) where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (applyEvent, bookChart, bookCounterparties, bookLedger, bookReports)
import Domain.Book.Account
    ( Side (..)
    , accountId
    , findAccountByCode
    , parent
    )
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    , entryId
    , findPostedEntries
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Reporting (allReports, finalizedId)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Query.Export
import Query.Traceability (NodeRef (..), TraceProjection, projectTrace)
import Support.AppFixtures (Scenario (..), scenario)
import Support.History (History (..), richHistory)


field :: Text -> ExportValue -> Maybe ExportValue
field key = \case
    ValueObject pairs -> lookup key pairs
    _ -> Nothing


textField :: Text -> ExportValue -> Maybe Text
textField key value = case field key value of
    Just (ValueText text) -> Just text
    _ -> Nothing


listField :: Text -> ExportValue -> [ExportValue]
listField key value = case field key value of
    Just (ValueList values) -> values
    _ -> []


codes :: ExportDocument -> [Text]
codes = map omissionCode . documentOmissions


expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure


projectionOf :: History -> IO TraceProjection
projectionOf history =
    expectRight (projectTrace [(header, toList events) | (header, events) <- historyTxs history])


spec :: Spec
spec = do
    describe "FR-EXP-002 仕訳の出力" do
        it "exports every line with account, side, amount, currency, description and origin ids" do
            sc <- scenario
            document <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            table <- maybe (fail "no table") pure (documentTable document)
            documentRows document `shouldBe` 4
            tableColumns table
                `shouldSatisfy` \columns ->
                    all
                        (`elem` columns)
                        [ "journal_id"
                        , "line_no"
                        , "accounting_date"
                        , "account_code"
                        , "account_name"
                        , "side"
                        , "amount_minor"
                        , "currency"
                        , "description"
                        , "counterparty_id"
                        , "counterparty_name"
                        , "decision_ids"
                        , "fact_ids"
                        , "evidence_ids"
                        ]
            let
                column name =
                    fromMaybe (-1) (lookup name (zip (tableColumns table) [0 ..]))
                cell name row = row !! column name
                amounts = map (cell "amount_minor") (tableRows table)
                sides = map (cell "side") (tableRows table)
                descriptions = map (cell "description") (tableRows table)
            amounts
                `shouldBe` map
                    ValueText
                    ["100000", "100000", "60000", "60000"]
            sides
                `shouldBe` map
                    ValueText
                    ["debit", "credit", "debit", "credit"]
            descriptions
                `shouldSatisfy` all
                    (`elem` [ValueText "機材の購入", ValueText "未払金の支払"])
            map (cell "currency") (tableRows table)
                `shouldBe` replicate 4 (ValueText "JPY")
            -- 由来の識別子（判断・事実）が空でない
            map (cell "decision_ids") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")
            map (cell "fact_ids") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")

        it "FR-INT-003 FR-EXP-006 marks the JSON envelope as a plaintext copy and lists omissions" do
            sc <- scenario
            document <- expectRight (journalExport ExportJson emptyExportScope (scState sc))
            json <- maybe (fail "no json") pure (documentJson document)
            textField "format" json `shouldBe` Just "owl-export/1"
            textField "kind" json `shouldBe` Just "journal"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            field "encrypted" json `shouldBe` Just (ValueBool False)
            let
                rows = listField "rows" json
            length rows `shouldBe` 4
            map (textField "amount_minor") rows
                `shouldBe` map Just ["100000", "100000", "60000", "60000"]
            -- 金額は JSON 数値でなく文字列（精度を失わない）
            map (field "amount_minor") rows
                `shouldSatisfy` all \case
                    Just (ValueText _) -> True
                    _ -> False
            codes document `shouldContain` ["evidence-originals"]
            csv <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            codes csv `shouldContain` ["decision-rationale", "relations"]

        it "FR-EXP-005 filters by accounting date range, account (with descendants) and counterparty" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                accountOf code = accountId <$> findAccountByCode code chart
            ranged <-
                expectRight
                    ( journalExport
                        ExportCsv
                        emptyExportScope {
                            scopeFrom = Just (fromGregorian 2027 2 11)
                            , scopeTo = Just (fromGregorian 2027 2 28)
                            }
                        state
                    )
            documentRows ranged `shouldBe` 2
            payable <- maybe (fail "no 2012") pure (accountOf "2012")
            byAccount <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just payable} state)
            documentRows byAccount `shouldBe` 2
            -- 親科目で絞ると子孫の明細も含む
            parentId <-
                maybe (fail "no parent") pure (findAccountByCode "2012" chart >>= parent)
            byParent <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just parentId} state)
            documentRows byParent `shouldSatisfy` (>= 2)
            counterparties <- pure (findAllCounterparties (bookCounterparties state))
            case counterparties of
                [] -> expectationFailure "no counterparty in scenario"
                first : _ -> do
                    byCounterparty <-
                        expectRight
                            ( journalExport
                                ExportCsv
                                emptyExportScope {
                                    scopeCounterparty = Just (counterpartyId first)
                                    }
                                state
                            )
                    documentRows byCounterparty `shouldSatisfy` (> 0)
                    documentRows byCounterparty `shouldSatisfy` (<= 4)

        it "keeps drafts, marked as drafts, instead of silently dropping them" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                debit = accountId <$> findAccountByCode "1111" chart
                credit = accountId <$> findAccountByCode "2012" chart
                positive = either (const Nothing) Just (mkPositive (Money JPY 5000))
                reason = either (const Nothing) Just (mkReason "下書きの確認")
            case (debit, credit, positive, reason) of
                (Just d, Just c, Just amount, Just why) -> do
                    draft <-
                        expectRight
                            ( createDraftEntry
                                (Id (UUID.fromWords 0 0 0 77))
                                DraftInput {
                                    diKind = Regular
                                    , diDate = fromGregorian 2027 3 1
                                    , diDescription = "下書き仕訳"
                                    , diLines =
                                        [ LineInput d Nothing Debit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        , LineInput c Nothing Credit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        ]
                                    , diOrigin = Manual why
                                    , diPostingKey = Nothing
                                    , diReversal = Nothing
                                    }
                            )
                    let
                        withDraft = applyEvent state (JournalEvent (JournalDrafted draft))
                    document <- expectRight (journalExport ExportJson emptyExportScope withDraft)
                    json <- maybe (fail "no json") pure (documentJson document)
                    let
                        rows = listField "rows" json
                        statuses = map (textField "entry_status") rows
                    length rows `shouldBe` 6
                    statuses `shouldContain` [Just "draft"]
                    statuses `shouldContain` [Just "posted"]
                _ -> expectationFailure "fixture accounts are missing"

        it "rejects the text format for journals" do
            sc <- scenario
            journalExport ExportText emptyExportScope (scState sc)
                `shouldBe` Left (UnsupportedExportFormat ExportText)

    describe "FR-EXP-003 財務情報の出力" do
        it "exports finalized reports with header metadata and figure rows" do
            history <- richHistory
            let
                state = historyState history
            document <- expectRight (reportExport ExportJson emptyExportScope Nothing state)
            json <- maybe (fail "no json") pure (documentJson document)
            let
                reports = listField "reports" json
            length reports `shouldSatisfy` (>= 1)
            case reports of
                [] -> expectationFailure "no report"
                report : _ -> do
                    textField "kind" report `shouldBe` Just "trial-balance"
                    isJust (textField "title" report) `shouldBe` True
                    isJust (textField "status" report) `shouldBe` True
                    isJust (field "range" report) `shouldBe` True
                    isJust (field "policies" report) `shouldBe` True
                    listField "limitations" report `shouldSatisfy` (not . null)
                    listField "figures" report `shouldSatisfy` (not . null)
                    map (textField "amount_minor") (listField "figures" report)
                        `shouldSatisfy` all isJust
            documentRows document `shouldSatisfy` (> 0)

        it "exports one specified report as CSV and as text" do
            history <- richHistory
            let
                state = historyState history
            case allReports (bookReports state) of
                [] -> expectationFailure "no finalized report in rich history"
                finalized : _ -> do
                    let
                        reportId = finalizedId finalized
                    csv <-
                        expectRight
                            (reportExport ExportCsv emptyExportScope (Just reportId) state)
                    table <- maybe (fail "no table") pure (documentTable csv)
                    tableColumns table
                        `shouldSatisfy` \columns ->
                            all
                                (`elem` columns)
                                ["report_id", "figure_key", "label", "amount_minor", "currency"]
                    documentRows csv `shouldSatisfy` (> 0)
                    codes csv `shouldContain` ["figure-contributions"]
                    text <-
                        expectRight
                            (reportExport ExportText emptyExportScope (Just reportId) state)
                    body <- maybe (fail "no text") pure (documentText text)
                    body `shouldSatisfy` T.isInfixOf "trial-balance"

        it "FR-EXP-005 refuses a specified report outside the range and an empty selection" do
            history <- richHistory
            let
                state = historyState history
                past =
                    emptyExportScope {
                        scopeFrom = Just (fromGregorian 2020 1 1)
                        , scopeTo = Just (fromGregorian 2020 12 31)
                        }
            case allReports (bookReports state) of
                [] -> expectationFailure "no finalized report in rich history"
                finalized : _ -> do
                    reportExport ExportCsv past (Just (finalizedId finalized)) state
                        `shouldBe` Left (ReportNotInScope (finalizedId finalized))
                    reportExport ExportCsv past Nothing state
                        `shouldBe` Left NoFinalizedReport

        it "reports no finalized report instead of an empty file" do
            sc <- scenario
            reportExport ExportCsv emptyExportScope Nothing (scState sc)
                `shouldBe` Left NoFinalizedReport

    describe "FR-EXP-004 追跡情報の出力" do
        it "exports nodes and relations with kinds, amounts and recording transactions" do
            history <- richHistory
            projection <- projectionOf history
            let
                document = traceExport emptyExportScope Nothing projection
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "trace"
            let
                nodes = listField "nodes" json
                edges = listField "edges" json
            nodes `shouldSatisfy` (not . null)
            edges `shouldSatisfy` (not . null)
            map (textField "kind") nodes `shouldSatisfy` all isJust
            map (textField "relation") edges `shouldSatisfy` all isJust
            map (textField "from") edges `shouldSatisfy` all isJust
            map (textField "to") edges `shouldSatisfy` all isJust
            codes document `shouldContain` ["evidence-originals"]
            documentRows document `shouldBe` length nodes + length edges

        it "scopes the graph to the records reachable from one node" do
            history <- richHistory
            projection <- projectionOf history
            let
                whole = traceExport emptyExportScope Nothing projection
                entries = findPostedEntries (bookLedger (historyState history))
            case entries of
                [] -> expectationFailure "no posted entry in rich history"
                entry : _ -> do
                    let
                        scoped =
                            traceExport
                                emptyExportScope
                                (Just (EntityNode (RefJournal (entryId entry))))
                                projection
                    json <- maybe (fail "no json") pure (documentJson scoped)
                    let
                        nodes = listField "nodes" json
                        displays = map (textField "display_id") nodes
                    nodes `shouldSatisfy` (not . null)
                    displays `shouldSatisfy` any isJust
                    documentRows scoped `shouldSatisfy` (< documentRows whole)

    describe "FR-EXP-001 帳簿全体の出力" do
        it "exports journal, masters, reports, evidence metadata and relations in one document" do
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight (allExport emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "all"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            listField "journal" json `shouldSatisfy` (not . null)
            listField "accounts" json `shouldSatisfy` (not . null)
            listField "counterparties" json `shouldSatisfy` (not . null)
            listField "reports" json `shouldSatisfy` (not . null)
            listField "evidence" json `shouldSatisfy` (not . null)
            isJust (field "trace" json) `shouldBe` True
            -- 証憑の原本と、含めていない集約は欠落として明示する
            codes document `shouldContain` ["evidence-originals", "other-aggregates"]
            -- 証憑の所在（保存先のパス）は出さない
            map (field "location") (listField "evidence" json)
                `shouldBe` replicate (length (listField "evidence" json)) Nothing

    describe "FR-INS-005 完全な税務調査向けの出力（T15-01）" do
        it
            "includes accounting records, decisions, tax and preservation assessments, corrections and the audit trail"
            do
                history <- richHistory
                projection <- projectionOf history
                document <-
                    expectRight
                        (inspectionExport ExportJson emptyExportScope (historyState history) projection)
                json <- maybe (fail "no json") pure (documentJson document)
                textField "kind" json `shouldBe` Just "inspection"
                field "copy_not_original" json `shouldBe` Just (ValueBool True)
                field "encrypted" json `shouldBe` Just (ValueBool False)
                listField "journal" json `shouldSatisfy` (not . null)
                listField "decisions" json `shouldSatisfy` (not . null)
                isJust (field "tax" json) `shouldBe` True
                isJust (field "preservation" json) `shouldBe` True
                isJust (field "taxpayer" json) `shouldBe` True
                listField "legal_rules" json `shouldSatisfy` (not . null)
                -- 訂正・取消の履歴と監査の証跡（関係・記録 Tx）
                isJust (field "corrections" json) `shouldBe` True
                isJust (field "audit_trail" json) `shouldBe` True
                isJust (field "needs_review" json) `shouldBe` True
                -- 原本そのものは含めず、欠落として明示する（原本は compliance export）
                codes document `shouldContain` ["evidence-originals"]
                codes document `shouldNotContain` ["other-aggregates"]
                map (field "location") (listField "evidence" json)
                    `shouldBe` replicate (length (listField "evidence" json)) Nothing
        it "renders a text summary and refuses csv and partial filters" do
            sc <- scenario
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight
                    (inspectionExport ExportText emptyExportScope (historyState history) projection)
            body <- maybe (fail "no text") pure (documentText document)
            body `shouldSatisfy` T.isInfixOf "inspection"
            inspectionExport ExportCsv emptyExportScope (scState sc) projection
                `shouldBe` Left (UnsupportedExportFormat ExportCsv)
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    inspectionExport
                        ExportJson
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        (scState sc)
                        projection
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-INT-001 hledger 形式の出力（T15-02）" do
        it "writes balanced transactions with dates, account paths and signed JPY amounts" do
            sc <- scenario
            document <- expectRight (hledgerExport emptyExportScope (scState sc))
            documentFormat document `shouldBe` ExportHledgerFormat
            body <- maybe (fail "no text") pure (documentText document)
            let
                ls = T.lines body
                postings = filter (T.isPrefixOf "    ") ls
                amounts =
                    [ read (T.unpack amount) :: Integer
                    | line <- postings
                    , (amount, currency) <- zip (T.words line) (drop 1 (T.words line))
                    , currency == "JPY"
                    ]
            -- 仕訳 2 件・明細 4 行、貸借は符号付きで合計ゼロ
            length postings `shouldBe` 4
            sum amounts `shouldBe` 0
            amounts `shouldSatisfy` all (/= 0)
            ls `shouldSatisfy` any (T.isInfixOf "機材の購入")
            body `shouldSatisfy` T.isInfixOf " JPY"
            body `shouldSatisfy` T.isInfixOf "owl_entry:"
            mapM_ (\code -> codes document `shouldContain` [code]) ["hledger-details", "evidence-originals"]
        it "escapes separators in descriptions and account names instead of breaking the journal" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                debit = accountId <$> findAccountByCode "1111" chart
                credit = accountId <$> findAccountByCode "2012" chart
                positive = either (const Nothing) Just (mkPositive (Money JPY 7000))
                reason = either (const Nothing) Just (mkReason "記号の確認")
            case (debit, credit, positive, reason) of
                (Just d, Just c, Just amount, Just why) -> do
                    draft <-
                        expectRight
                            ( createDraftEntry
                                (Id (UUID.fromWords 0 0 0 78))
                                DraftInput {
                                    diKind = Regular
                                    , diDate = fromGregorian 2027 3 2
                                    , diDescription = "a;b\nc  d"
                                    , diLines =
                                        [ LineInput d Nothing Debit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        , LineInput c Nothing Credit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        ]
                                    , diOrigin = Manual why
                                    , diPostingKey = Nothing
                                    , diReversal = Nothing
                                    }
                            )
                    let
                        withDraft = applyEvent state (JournalEvent (JournalDrafted draft))
                    document <- expectRight (hledgerExport emptyExportScope withDraft)
                    body <- maybe (fail "no text") pure (documentText document)
                    -- 摘要の ; と改行でコメント化・行分割しない。下書きは ! で示す
                    body `shouldSatisfy` (not . T.isInfixOf "a;b")
                    body `shouldSatisfy` T.isInfixOf "! a"
                    -- どの行も日付行・明細行・コメント行・空行のどれか
                    T.lines body
                        `shouldSatisfy` all
                            ( \line ->
                                T.null line
                                    || T.isPrefixOf ";" line
                                    || T.isPrefixOf "    " line
                                    || T.isPrefixOf "20" line
                            )
                _ -> expectationFailure "fixture accounts are missing"
        it "refuses account and counterparty filters that would unbalance transactions" do
            sc <- scenario
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    hledgerExport
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        (scState sc)
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-RUL-007 専門家に見せる資料（T15-03）" do
        it "parses the document codes and rejects unknown ones" do
            map
                parseAdvisorDocument
                [ "blue-return"
                , "income-expense"
                , "consumption-tax"
                , "corporate-statements"
                , "account-breakdown"
                , "business-overview"
                ]
                `shouldBe` map
                    Just
                    [ AdvisorBlueReturn
                    , AdvisorIncomeExpense
                    , AdvisorConsumptionTax
                    , AdvisorCorporateStatements
                    , AdvisorAccountBreakdown
                    , AdvisorBusinessOverview
                    ]
            parseAdvisorDocument "tax-return" `shouldBe` Nothing
            map advisorDocumentCode [minBound .. maxBound]
                `shouldBe` [ "blue-return"
                           , "income-expense"
                           , "consumption-tax"
                           , "corporate-statements"
                           , "account-breakdown"
                           , "business-overview"
                           ]
        it "puts needs-review first and gives every figure its basis and undecided mapping" do
            sc <- scenario
            document <-
                expectRight
                    (advisorExport ExportJson emptyExportScope (Just AdvisorBlueReturn) (scState sc))
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "advisor"
            -- 先頭の区画が要確認であること（キーの順序で確かめる）
            case json of
                ValueObject pairs ->
                    map fst pairs
                        `shouldSatisfy` \keys ->
                            case (lookup "needs_review" (zip keys [0 :: Int ..]), lookup "figures" (zip keys [0 :: Int ..])) of
                                (Just n, Just f) -> n < f
                                _ -> False
                _ -> expectationFailure "not an object"
            let
                figures = listField "figures" json
            figures `shouldSatisfy` (not . null)
            map (textField "mapping_status") figures
                `shouldBe` replicate (length figures) (Just "undecided")
            map (field "basis") figures `shouldSatisfy` all isJust
            map (textField "net_minor") figures `shouldSatisfy` all isJust
            -- 申告書そのもの・専門家の保証・当局の認定ではないこと
            listField "notices" json
                `shouldContain` [ValueText "not-a-filing-form", ValueText "not-an-expert-guarantee"]
            codes document `shouldContain` ["advisor-field-mapping"]
            isJust (field "sources" json) `shouldBe` True
        it "derives consumption-tax figures from recorded assessments only" do
            history <- richHistory
            document <-
                expectRight
                    ( advisorExport
                        ExportJson
                        emptyExportScope
                        (Just AdvisorConsumptionTax)
                        (historyState history)
                    )
            json <- maybe (fail "no json") pure (documentJson document)
            isJust (field "tax_assessments" json) `shouldBe` True
            textField "document" json `shouldBe` Just "consumption-tax"
        it "renders text and csv, and refuses partial filters" do
            sc <- scenario
            text <-
                expectRight
                    (advisorExport ExportText emptyExportScope Nothing (scState sc))
            body <- maybe (fail "no text") pure (documentText text)
            body `shouldSatisfy` T.isInfixOf "advisor"
            csv <-
                expectRight (advisorExport ExportCsv emptyExportScope Nothing (scState sc))
            table <- maybe (fail "no table") pure (documentTable csv)
            mapM_ (\column -> tableColumns table `shouldContain` [column]) ["net_minor", "mapping_status"]
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    advisorExport
                        ExportJson
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        Nothing
                        (scState sc)
                        `shouldBe` Left UnsupportedExportScope
