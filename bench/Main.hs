{- | 実行時間とメモリの計測（tasty-bench。CLAUDE.md 8 の REFACTOR）。

テストで使う履歴（全種類のイベントを生む 'richHistory'、12 か月の締め）と、件数を増やした入力で、
ユースケース・再生・符号化・読み取りモデル・規則の選択・IPC の符号化を測る。
件数を増やす計測は、計算量の悪化（二乗になるなど）を見つけるためのもの。

使い方は justfile（@just bench@・@just bench-save@・@just bench-compare@）。
-}
module Main (main) where

import Data.Aeson (eitherDecode)
import Data.Data (Data, gmapQ)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID, fromWords)
import Test.Tasty.Bench

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Book
    ( TxHeader (..)
    , bookChart
    , bookHead
    , bookLedger
    , bookYears
    , checkBook
    , emptyCheckInputs
    )
import Domain.Book.Account (AccountType (..))
import Domain.Book.Transaction (linearize)
import Domain.Counterparty (emptyCounterparties)
import Domain.Decision (PeriodEffect (..))
import Domain.Event (DomainEvent)
import Domain.Evidence (hashContent)
import Domain.Ledger.JournalEntry (LedgerState, findPostedEntries, lineIds)
import Domain.LegalRule
import Domain.Preservation.Retention
    ( DocumentCategory (..)
    , RetentionInput (..)
    , RetentionResult (..)
    , calculateRetention
    )
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Reason (mkReason)
import Domain.Taxpayer (Filing (..))
import Infrastructure.Codec (TxBody (..), canonicalJson, decodeTxBody, encodeTxBody)
import Infrastructure.Crypto (open, seal)
import Infrastructure.Ipc.Message (ToEngine (..), encodeToEngine, parseAddress, renderAddress)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Journal.JournalList (presentJournal)
import Interface.Presenter.LegalRule.Review (presentRuleBasis)
import Interface.Presenter.Master.Lookup (presentLookup)
import Interface.Presenter.Master.MasterList (presentMaster)
import Interface.View.Notice (wrapLine)
import Query.History (RecordedAt (..), asRecordedAt, knowledgeAt)
import Query.JournalView (journalView)
import Query.OpenItemView (emptyOpenItemProjection)
import Query.SubaccountBalanceView (subaccountBalanceView)
import Support.AppFixtures (createRequest, purchase)
import Support.History
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (calendarYear)

import Domain.Actor qualified as Actor
import Domain.Book.Account qualified as Account
import Domain.Contract qualified as Contract
import Domain.Deadline qualified as Deadline
import Domain.Evidence qualified as Evidence
import Domain.Office qualified as Office
import Domain.Period.FiscalYear qualified as Year
import Domain.Reporting qualified as Report
import Query.OpenItemView qualified as OpenItems


-- | 結果を最後まで評価する。帳簿の型はどれも 'Data' を導出しているので、'NFData' を足さずに済む。
deepForce :: Data a => a -> ()
deepForce x = x `seq` foldr seq () (gmapQ deepForce x)


-- | 取引を @n@ 件記録した帳簿の履歴。
transactions :: Int -> IO History
transactions n = recording \r -> do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    mapM_ (\i -> commit r ("transaction " <> show i) \e s -> recordTransaction e s purchase) [1 .. n]


-- | 履歴の現在の Tx を基準にした報告の文脈。
reportContextOf :: History -> Report.ReportContext
reportContextOf h =
    Report.ReportContext
        (bookChart s)
        (bookLedger s)
        (bookYears s)
        (fromMaybe (Id (fromWords 0 0 0 0)) (bookHead s))
        []
    where
        s = historyState h


balanceSheetOf :: History -> Report.ReportSpec
balanceSheetOf h =
    Report.ReportSpec
        Report.BalanceSheet
        (Report.AsOfDay (fromGregorian 2027 12 31))
        Report.PostedOnly
        (Report.snapshotTransaction (reportContextOf h))
        1


reportId :: Report.ReportId
reportId = Id (fromWords 0 0 0 1)


-- | 貸借対照表を確定・承認・交付した状態。途中で拒否されたら空。
issuedOf :: History -> Report.ReportState
issuedOf h = either (const Report.emptyReports) id $ do
    finalization <- Report.finalize (reportContextOf h) reportId (balanceSheetOf h) Report.emptyReports
    finalized <- case finalization of
        Report.NewReport event -> Right (Report.applyEvent Report.emptyReports event)
        Report.ExistingReport _ -> Left Report.LineageMismatch
    approved <-
        Report.applyEvent finalized <$> Report.approveReport reportId (fromGregorian 2027 12 31) finalized
    Report.applyEvent approved
        <$> Report.issueReport
            reportId
            (Report.Issuance (fromGregorian 2028 1 5) Report.Delivery "owner" Nothing Nothing)
            approved


restatement, reclassification :: Report.ReportLineage
restatement = Report.Restates reportId (Id (fromWords 0 0 0 2) :| [])
reclassification = either (error . show) (Report.Reclassifies reportId) (mkReason "bench")


-- | 交付済みの貸借対照表を修正する。修正再表示では、資産と負債の科目に 50 組の影響額を置く。
amend
    :: History
    -> Report.ReportLineage
    -> Report.ReportState
    -> Either Report.ReportError Report.Finalization
amend h lineage =
    Report.amendReport
        (Report.AmendContext chart (bookYears s) effects)
        (Id (fromWords 0 0 0 3))
        (Report.ReportEdition "amended" [] lineage)
    where
        s = historyState h
        chart = bookChart s
        effects =
            [ (Id (fromWords 0 0 0 2), PeriodEffect year account (Money JPY amount) Nothing)
            | year <- take 1 (map Year.fiscalYearId (Year.fiscalYears (bookYears s)))
            , (account, amount) <- take 100 (cycle (zip (accountsOf Asset <> accountsOf Liability) [1, -1]))
            ]
        accountsOf kind = take 1 [Account.accountId a | a <- Account.findAllAccounts chart, Account.accountType a == kind]


-- | 内容の違う証憑を @n@ 件取得した状態（重複の検査は件数に比例する）。
acquired :: Int -> Evidence.EvidenceState
acquired n = foldl' step Evidence.emptyEvidenceState [1 .. n]
    where
        step s i = either (const s) (foldl' Evidence.applyEvent s) (Evidence.decide ctx (command i) s)
        ctx = Evidence.EvidenceContext (const False) (\_ _ -> Nothing) emptyCounterparties
        command i =
            Evidence.AcquireEvidence
                (Id (uuidOf i))
                Evidence.EvidenceInput {
                    Evidence.eiArtifact = Id (uuidOf (i + n))
                    , Evidence.eiHash = hashContent (BC.pack (show i))
                    , Evidence.eiSize = 1024
                    , Evidence.eiMediaType = "application/pdf"
                    , Evidence.eiOriginalName = "invoice.pdf"
                    , Evidence.eiAcquisition =
                        Evidence.Acquisition
                            Evidence.WebDownload
                            (UTCTime (fromGregorian 2027 1 1) 0)
                            (User "owner")
                            Nothing
                    , Evidence.eiKind = Evidence.Invoice
                    , Evidence.eiNote = Nothing
                    }


-- | 投影を組み立て、記帳したすべての明細の未消込を問い合わせる。
openItems :: LedgerState -> [(TxHeader, [DomainEvent])] -> Int
openItems ledger txs =
    length
        ( show
            [ OpenItems.findOpenItemView (fromGregorian 2027 12 31) l projection
            | e <- findPostedEntries ledger
            , l <- lineIds e
            ]
        )
    where
        projection = foldl' OpenItems.applyEvent emptyOpenItemProjection (concatMap snd txs)


-- | 50 件ずつの組を 20 回採用した状態（版は合わせて 2000）。
adoptedTwenty :: LegalRuleState
adoptedTwenty =
    foldl'
        applyEvent
        emptyLegalRuleState
        [ RuleSetAdopted (rulesIn (T.pack ("set-" <> show k)) [k * 50 + 1 .. k * 50 + 50])
        | k <- [0 .. 19 :: Int]
        ]


uuidOf :: Int -> UUID
uuidOf i = fromWords 0 0 0 (fromIntegral i)


-- | 規則 @n@ 件それぞれに 2 つの版がある組（架空のデータ）。
rules :: Int -> RuleSet
rules n = rulesIn "bench" [1 .. n]


-- | 番号 @is@ の規則それぞれに 2 つの版がある、版 @v@ の組。
rulesIn :: T.Text -> [Int] -> RuleSet
rulesIn setVersion is =
    either (error . show) id
        $ mkRuleSet (fromMaybe (error "set version") (mkRuleSetVersion setVersion))
        $ concat
            [ [ rule i 1 (fromGregorian 2026 10 1) (Just (fromGregorian 2027 9 30))
              , rule i 2 (fromGregorian 2027 10 1) Nothing
              ]
            | i <- is
            ]
    where
        rule i v from until' =
            LegalRule {
                ruleId = ruleIdOf i
                , ruleVersion = fromMaybe (error "version") (mkRuleVersion v)
                , appliesTo = anyone
                , effective = EffectivePeriod (fromGregorian 2026 4 1) from until'
                , preconditions = []
                , value = Percentage 0.2
                , exceptions = []
                , evaluator = EvaluatorVersion 1
                , source =
                    Source
                        "国税庁"
                        "bench"
                        "https://www.nta.go.jp/bench"
                        (fromGregorian 2025 4 1)
                        "1"
                        (Just (fromGregorian 2026 12 1))
                , review = PrimarySourceChecked
                }


ruleIdOf :: Int -> RuleId
ruleIdOf i = fromMaybe (error "rule id") (mkRuleId (T.pack ("bench.rule-" <> show i)))


-- | 科目コードの識別子（標準勘定科目にあるもの）。
accountIdOf :: T.Text -> History -> Account.AccountId
accountIdOf code h =
    maybe
        (error "account")
        Account.accountId
        (Account.findAccountByCode code (bookChart (historyState h)))


-- | 事業所を @n@ 件登録した状態（最初の事業所が主たる事業所）。
offices :: Int -> Office.OfficeState
offices n =
    foldl'
        Office.applyEvent
        Office.emptyOffices
        [ Office.OfficeRegistered (officeIdOf i) officeInput (i == 1)
        | i <- [1 .. n]
        ]


officeIdOf :: Int -> Office.OfficeId
officeIdOf i = Id (fromWords 0 0 1 (fromIntegral i))


retentionOn :: DateRange -> DocumentCategory -> Day -> RetentionInput
retentionOn year category base =
    RetentionInput {
        retentionTaxpayer = IndividualBusiness
        , retentionFiling = BlueReturn
        , retentionCategory = category
        , retentionBaseDay = Just base
        , retentionBusinessYear = year
        , retentionConsumptionTaxPeriod = Nothing
        , retentionDeductionClaimed = Nothing
        , retentionLossYear = Nothing
        , retentionFilingExtension = 0
        }


officeInput :: Office.OfficeInput
officeInput = Office.OfficeInput "本店" (Office.OfficeAddress Nothing ("東京都" :| [])) (fromGregorian 2027 1 1)


-- | 親の TxDigest は親の ID から作る（Codec だけを測る）。
encodeTx :: TxHeader -> [DomainEvent] -> LBS.ByteString
encodeTx header events =
    either
        (const "")
        canonicalJson
        (encodeTxBody (\(Id u) -> Just (sha256Text (T.pack (show u)))) UUID.nil header events)


decodeTx :: LBS.ByteString -> Either String [DomainEvent]
decodeTx bytes = bodyEvents <$> (eitherDecode bytes >>= decodeTxBody)


main :: IO ()
main = do
    let
        cryptoKey = BA.convert (BS.replicate 32 7)
        plaintext = BS.replicate 4096 42
        aad = "owl/benchmark"
    (nonce, ciphertext) <- seal cryptoKey aad plaintext >>= either fail pure
    rich <- richHistory
    closing <- closingHistory
    many <- transactions 300
    bundled <- bundledRules
    year <- calendarYear 2026
    let
        txsOf h = [(header, toList events) | (header, events) <- historyTxs h]
        encoded h = map (uncurry encodeTx) (txsOf h)
        latest = AtTime (UTCTime (fromGregorian 2100 1 1) 0)
        ledgerOf = bookLedger . historyState
        evidenceSizes = [100, 400]
    defaultMain
        [ bgroup
            "crypto"
            [ bench "seal 4 KiB" (whnfIO (either (const 0) (BS.length . snd) <$> seal cryptoKey aad plaintext))
            , bench "open 4 KiB" (whnf (either (const 0) BS.length . open cryptoKey nonce aad) ciphertext)
            ]
        , bgroup
            "application"
            [ bench "rich history (every use case)" (whnfIO (deepForce . historyState <$> richHistory))
            , bench "closing history (12 months)" (whnfIO (deepForce . historyState <$> closingHistory))
            , bench "record 100 transactions" (whnfIO (deepForce . historyState <$> transactions 100))
            , bench "record 300 transactions" (whnfIO (deepForce . historyState <$> transactions 300))
            ]
        , bgroup
            "replay"
            [ bench "rich" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf rich))
            , bench "300 transactions" (whnf (either (const ()) deepForce . asRecordedAt latest) (txsOf many))
            ]
        , bgroup
            "codec"
            [ bench "encode rich" (whnf (sum . map LBS.length . encoded) rich)
            , bench
                "decode rich"
                (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded rich))
            , bench "encode 300 transactions" (whnf (sum . map LBS.length . encoded) many)
            , bench
                "decode 300 transactions"
                (whnf (length . mapMaybe (either (const Nothing) Just . decodeTx)) (encoded many))
            ]
        , bgroup
            "query"
            [ bench "journal view (300 transactions)" (whnf (length . show . journalView) (ledgerOf many))
            , bench "open items (300 transactions)" (whnf (openItems (ledgerOf many)) (txsOf many))
            , bench
                "subaccount balances (300 transactions)"
                ( whnf
                    ( length
                        . show
                        . ( \h ->
                                subaccountBalanceView
                                    (bookChart (historyState h))
                                    (ledgerOf h)
                                    (accountIdOf "1012" h)
                                    (fromGregorian 2027 12 31)
                          )
                    )
                    many
                )
            , bench
                "knowledge at (rich)"
                (whnf (length . show . knowledgeAt (fromGregorian 2027 12 31)) (historyState rich))
            , bench "lineage (closing)" (whnf (either (const ()) deepForce . linearize . map fst) (txsOf closing))
            ]
        , bgroup
            "reporting"
            [ bench
                "balance sheet (300 transactions)"
                (whnf (either (const ()) deepForce . Report.report (reportContextOf many)) (balanceSheetOf many))
            , bench
                "restate with 100 effects (300 transactions)"
                (whnf (either (const ()) deepForce . amend many restatement) (issuedOf many))
            , bench
                "reclassify (300 transactions)"
                (whnf (either (const ()) deepForce . amend many reclassification) (issuedOf many))
            ]
        , bgroup
            "master"
            [ bench
                "close the primary office among 200"
                ( whnf
                    ( either (const ()) deepForce
                        . Office.decide
                            ( Office.CloseOffice
                                (officeIdOf 1)
                                (fromGregorian 2027 6 30)
                                (Just (officeIdOf 2))
                                (fromMaybe (error "reason") (either (const Nothing) Just (mkReason "移転")))
                            )
                    )
                    (offices 200)
                )
            , bench "check 200 offices" (whnf (length . Office.validateOffices) (offices 200))
            , bench
                "check the book (300 transactions)"
                (whnf (length . show . checkBook emptyCheckInputs) (historyState many))
            ]
        , bgroup
            "evidence"
            [bench ("acquire " <> show n) (whnf (deepForce . acquired) n) | n <- evidenceSizes]
        , bgroup
            "retention"
            [ bench
                "every day of a year, every category (bundled rules)"
                ( whnf
                    ( \set ->
                        sum
                            [ length (retentionComponents (calculateRetention set (retentionOn year category base)))
                            | category <- [minBound .. maxBound]
                            , base <- [fromGregorian 2026 1 1 .. fromGregorian 2026 12 31]
                            ]
                    )
                    bundled
                )
            ]
        , bgroup
            "legal rule"
            [ bench
                "select from 1000 rules"
                ( whnf
                    ( \set ->
                        deepForce
                            [ selectRule set (ruleIdOf i) (Subject Nothing Nothing Nothing) (fromGregorian 2027 10 1)
                            | i <- [1 .. 1000]
                            ]
                    )
                    (rules 500)
                )
            , bench
                "adopt 500 known rules onto 20 sets"
                ( whnf
                    (either (const ()) deepForce . decide (AdoptRuleSet (rulesIn "again" [1 .. 500])))
                    adoptedTwenty
                )
            , bench
                "check a set of 1000 rules"
                ( whnf
                    ( either (const ()) deepForce
                        . mkRuleSet (fromMaybe (error "v") (mkRuleSetVersion "b"))
                        . ruleSetRules
                    )
                    (rules 500)
                )
            ]
        , bgroup
            "ipc"
            [ bench "encode announce" (whnf (BS.length . encodeToEngine) (Announce 42 (BS.replicate 32 7)))
            , bench
                "parse and render IPv6"
                (whnf (fmap (T.length . renderAddress) . parseAddress) "[2001:db8:0:0:1:0:0:1]:4433")
            ]
        , bgroup
            "actor"
            [ bench "register 200 actors with passkeys" (whnf (length . show . actorRegistry) 200)
            , bench "verify 200 approvals" (whnf verifyApprovals (actorRegistry 200))
            ]
        , bgroup
            "contract and deadline"
            [ bench
                "derive deadlines from 200 contracts (3 years)"
                ( whnf
                    ( length
                        . Deadline.deriveContractDeadlines
                            (fromGregorian 2026 1 1)
                            (fromGregorian 2028 12 31)
                    )
                    (contracts 200)
                )
            , bench
                "wrap a long notice at 80 columns"
                (whnf (sum . map T.length . wrapLine 80) (T.replicate 200 "会計処理の選択肢、"))
            ]
        , bgroup
            "presenter"
            [ bench
                "rule basis (1000 rules, both languages)"
                ( whnf
                    ( \set ->
                        length
                            (show [presentRuleBasis lang r | lang <- [English, Japanese], r <- ruleSetRules set])
                    )
                    (rules 500)
                )
            , bench
                "journal screen (300 transactions)"
                (whnf (length . show . presentJournal Japanese (Just "bench")) (ledgerOf many))
            , bench
                "lookup suggestions (every master, rich history)"
                ( whnf
                    ( \s ->
                        length
                            (show [presentLookup Japanese l typed s | l <- [minBound .. maxBound], typed <- ["", "1", "5"]])
                    )
                    (historyState rich)
                )
            , bench
                "master screen (every tab, rich history)"
                ( whnf
                    (\s -> length (show [presentMaster Japanese tab s | tab <- [minBound .. maxBound]]))
                    (historyState rich)
                )
            ]
        ]


-- | 利用者 n 人（先頭が Owner）と、各人のパスキー一つ。Epoch は操作ごとに進める。
actorRegistry :: Int -> Actor.ActorRegistry
actorRegistry n = foldl' step (Actor.emptyRegistry actorOrg) (zip [0 ..] (concatMap commands [1 .. n]))
    where
        commands i =
            [ Actor.RegisterActor
                (actorOf i)
                (T.pack ("actor " <> show i))
                (if i == 1 then Actor.Owner else Actor.Member)
            , Actor.AddCredential (actorOf i) (Actor.NewCredential (credentialOf i) (publicKeyOf i) "phone")
            ]
        step reg (e, cmd) =
            let
                context = (actorContext (Epoch e)) {Actor.ctxProofs = proofsFor cmd}
            in
                either (const reg) (foldl' (flip (Actor.applyEvent (Epoch e))) reg) (Actor.decide context cmd reg)
        proofsFor = \case
            Actor.AddCredential _ new ->
                [ PasskeyAssertion
                    actorOrg
                    (Actor.newCredentialKey new)
                    actorProofDigest
                    True
                    (evidenceOf' (Actor.newCredentialId new))
                ]
            _ -> []


verifyApprovals :: Actor.ActorRegistry -> Int
verifyApprovals reg =
    length
        [ ()
        | i <- [1 .. 200]
        , let
            digest = sha256Text ("tx-" <> T.show i)
        , Right _ <-
            [ Actor.verifyApproval
                reg
                (Epoch 1000)
                digest
                (actorOf i)
                (PasskeyAssertion actorOrg (publicKeyOf i) digest True (evidenceOf' (credentialOf i)))
            ]
        ]


actorOrg :: Actor.OrganizationId
actorOrg = Id (fromWords 1 2 3 4)


actorOf :: Int -> Actor.ActorId
actorOf i = Id (fromWords 9 9 9 (fromIntegral i))


credentialOf :: Int -> Actor.CredentialId
credentialOf i = fromMaybe (error "bench credential") (Actor.mkCredentialId (BC.pack (show i)))


publicKeyOf :: Int -> Actor.PasskeyPublicKey
publicKeyOf i =
    fromMaybe
        (error "bench key")
        (Actor.mkPasskeyPublicKey (BS.cons 4 (BS.replicate 64 (fromIntegral i))))


evidenceOf' :: Actor.CredentialId -> Actor.PasskeyEvidence
evidenceOf' c = Actor.PasskeyEvidence c "authData" "clientData" "signature"


actorProofDigest :: Digest 'CredentialProofPurpose
actorProofDigest = sha256Text "bench proof"


actorContext :: Epoch -> Actor.ActorContext
actorContext e =
    Actor.ActorContext {
        Actor.ctxBook = Id (fromWords 5 6 7 8)
        , Actor.ctxPeer = Id (fromWords 5 6 7 9)
        , Actor.ctxEpoch = e
        , Actor.ctxRecordedAt = UTCTime (fromGregorian 2026 12 11) 0
        , Actor.ctxApproval = Nothing
        , Actor.ctxRootSigned = False
        , Actor.ctxProofDigest = actorProofDigest
        , Actor.ctxProofs = []
        }


-- | 月払いの契約 n 件（期限の導出の計測用）。
contracts :: Int -> [Contract.Contract]
contracts n =
    Contract.findAllContracts $
        foldl'
            Contract.applyEvent
            Contract.emptyContracts
            [ Contract.ContractRegistered
                (Id (fromWords 7 7 7 (fromIntegral i)))
                Contract.ContractInput {
                    Contract.contractTitle = "契約" <> T.show i
                    , Contract.contractKind = Contract.LeaseContract
                    , Contract.contractCounterparty = Nothing
                    , Contract.contractStartsOn = fromGregorian 2026 4 1
                    , Contract.contractEndsOn = Just (fromGregorian 2028 3 31)
                    , Contract.contractRenewal = Contract.AutoRenewal 24
                    , Contract.contractNoticeDays = 90
                    , Contract.contractPayment =
                        Just
                            ( Contract.PaymentTerms
                                (Money JPY 120000)
                                (Contract.BillingCycle 1)
                                (fromGregorian 2026 4 30)
                            )
                    , Contract.contractNote = Nothing
                    }
            | i <- [1 .. n]
            ]
