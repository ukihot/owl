{- | アプリケーション層のテスト用の文脈と帳簿。識別子と時刻は決定論的に与える（設計書 10.3）。

識別子の供給は、呼び出しごとの違いが UUID の上位にしか出ないため、短縮 ID（末尾 8 桁）が
わざと衝突する。応答の表示形式と短縮 ID の解決が衝突を正しく扱うことを常に検証できる。
-}
module Support.AppFixtures where

import Crypto.Error (CryptoFailable (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (minutesToTimeZone)
import Data.Word (Word64)

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Asset.EstablishValuation (establishValuation)
import Application.Command.Asset.RegisterResource (registerResource)
import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Decision.ProposeDecision (proposeDecision)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Master.RegisterJournalTemplate (registerJournalTemplate)
import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentRequest (..))
import Application.Port.Assessment.ProposeAssessment
    ( ProposeAssessmentRequest (..)
    , ProposeAssessmentResponse (..)
    )
import Application.Port.Asset.EstablishValuation
import Application.Port.Asset.RegisterResource
import Application.Port.Book.CreateBook
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.Clearing.RecordClearing
import Application.Port.Decision.ProposeDecision
import Application.Port.Decision.RecordDecision
import Application.Port.Evidence.RegisterEvidence
import Application.Port.Fact.RecordFact
import Application.Port.Ingestion.DefineImportProfile
import Application.Port.Ingestion.ImportStatement
import Application.Port.Journal.CreateDraftJournal
import Application.Port.Master.RegisterCounterparty
import Application.Port.Master.RegisterJournalTemplate
import Application.Port.Master.RegisterOffice
    ( RegisterOfficeRequest (..)
    , RegisterOfficeResponse (..)
    )
import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
import Application.Port.Transaction.RecordTransaction
import Domain.Assessment (AssessmentId, ErrorConclusion (..))
import Domain.Asset (ResourceId)
import Domain.Book
    ( BookError (..)
    , BookState
    , bookAssessments
    , bookAssets
    , bookDecisions
    , bookFacts
    , bookIngestion
    , bookLedger
    , bookOffices
    , emptyBookState
    )
import Domain.Book.Account (Side (..))
import Domain.Book.Settings (EntityKind (..))
import Domain.Closing (ClosingError (..))
import Domain.Decision (DecisionId, DecisionKind (..))
import Domain.Evidence (AcquisitionMethod (..), DocumentKind (..))
import Domain.Fact (FactDates (..), FactId, FactKind (..), InitialFactStatus (..))
import Domain.Ingestion
    ( AmountColumns (..)
    , AmountFormat (..)
    , Column (..)
    , DateFormat (..)
    , Encoding (..)
    , NegativeFormat (..)
    , ObservationId
    , ProfileInput (..)
    , RawRow (..)
    )
import Domain.Ledger.Journal (EntryId, EntryKind (..))
import Domain.LegalRule
    ( EffectivePeriod (..)
    , EvaluatorVersion (..)
    , LegalRule (..)
    , ReviewStatus (..)
    , RuleSet
    , RuleValue (..)
    , Source (..)
    , anyone
    , mkRuleId
    , mkRuleSet
    , mkRuleSetVersion
    , mkRuleVersion
    )
import Domain.Master.Office (findPrimaryOffice, officeId)
import Domain.Membership
    ( OrganizationFounder (..)
    , PeerId
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    )
import Domain.Policy (StandardRef (IAS8), Treatment (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Check (checkId)
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))
import Interface.Controller.Form (Form)
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))
import Interface.Presenter.Notice (Notice (..))

import Domain.Master.Counterparty qualified as Counterparty


-- | 区別できる UUID を返す識別子の供給。@seed@ ごとに上位だけが異なる。
supplyFrom :: Word64 -> IdSupply
supplyFrom seed =
    mkIdSupply
        (\n -> UUID.fromWords64 (0x0196000000007000 + seed) (0x8000000000000000 + fromIntegral n))


at :: Day -> UTCTime
at d = UTCTime d 0


-- | テスト用の端末と、組織を作る端末の公開鍵（実鍵ではない）。
dummyPeer :: PeerId
dummyPeer = Id (UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e6f) -- Support.Store.testPeer と同じ端末


-- | 種 3（Root）・1（署名）・2（鍵交換）から導いた実鍵。復旧の署名も確かめられる。
dummyFounder :: OrganizationFounder
dummyFounder =
    OrganizationFounder
        dummyPeer
        (fromMaybe (error "fixture root key") (mkOrganizationRootKey (edPublic 3)))
        (fromMaybe (error "fixture signing key") (mkMemberSigningKey (edPublic 1)))
        (fromMaybe (error "fixture exchange key") (mkMemberExchangeKey (xPublic 2)))
    where
        edPublic n = case Ed.secretKey (BS.replicate 32 n) of
            CryptoPassed secret -> BA.convert (Ed.toPublic secret)
            CryptoFailed _ -> error "fixture key"
        xPublic n = case X25519.secretKey (BS.replicate 32 n) of
            CryptoPassed secret -> BA.convert (X25519.toPublic secret)
            CryptoFailed _ -> error "fixture key"


envOn :: Word64 -> CommandEnv
envOn seed =
    CommandEnv {
        envActor = declaredUser "owner"
        , envRecordedAt = at (fromGregorian 2027 3 1)
        , envBookZone = minutesToTimeZone 540
        , envIds = supplyFrom seed
        , envPeer = dummyPeer
        , envFounder = Just dummyFounder
        , envApproval = Nothing
        , envCredentialProofs = []
        , envProofAssertions = []
        , envProofDigest = sha256 ""
        , envDraft = False
        }


createRequest :: CreateBookRequest
createRequest =
    CreateBookRequest {
        cbName = "my-business"
        , cbEntityName = "山田商店"
        , cbEntityKind = SoleProprietor
        , cbCurrency = "JPY"
        , cbTimeZone = "Asia/Tokyo"
        , cbYearStart = fromGregorian 2027 1 1
        , cbYearEnd = fromGregorian 2027 12 31
        , cbOffice = OfficeRequest "本店" (Just "100-0001") "東京都千代田区千代田1-1" (fromGregorian 2027 1 1)
        }


-- | 主たる拠点の表示形式。主たる拠点がなければ空（どの ID にも解決しない）。
primaryOffice :: BookState -> Text
primaryOffice s = maybe mempty (displayOfficeIn (bookOffices s) . officeId) (findPrimaryOffice (bookOffices s))


-- | 帳簿の作成に続けて、普通預金（1012）に補助科目「01 みずほ銀行」を足した状態。
withBankSubaccount :: IO BookState
withBankSubaccount = do
    s <- bookCreated
    committedState
        <$> expectCommitted (addSubaccount (envOn 2) s (AddSubaccountRequest "1012" "01" "みずほ銀行"))


-- | 帳簿の作成に続けて支店を登録した状態と、支店の表示形式。
withBranchOffice :: IO (BookState, Text)
withBranchOffice = do
    s <- bookCreated
    c <-
        expectCommitted
            ( registerOffice
                (envOn 2)
                s
                (RegisterOfficeRequest (OfficeRequest "大阪支店" Nothing "大阪府大阪市北区1-1" (fromGregorian 2027 4 1)))
            )
    pure (committedState c, responseOffice (committedResponse c))


-- | 帳簿を作成した直後の状態。作成に失敗したらテスト失敗。
bookCreated :: IO BookState
bookCreated = committedState <$> expectCommitted (createBook (envOn 1) emptyBookState createRequest)


-- | 機材 100,000 円を未払金で購入（UC-003 の縮小版）。
purchase :: RecordTransactionRequest
purchase =
    RecordTransactionRequest {
        rtKind = Purchase
        , rtDate = fromGregorian 2027 2 10
        , rtDescription = "機材の購入"
        , rtCounterparty = Just "機材商事"
        , rtAmount = 100000
        , rtDebit = "1111"
        , rtCredit = "2012"
        , rtTreatment = CapitalizePPE
        , rtReason = Just "事業用の機材として資産計上"
        , rtRecordReason = "請求書に基づき手入力"
        , rtEvidence = []
        , rtPost = True
        }


-- | 未払金のうち 60,000 円の支払（UC-004 の縮小版）。
payment :: RecordTransactionRequest
payment =
    purchase {
        rtKind = Payment
        , rtDate = fromGregorian 2027 2 28
        , rtDescription = "未払金の支払"
        , rtAmount = 60000
        , rtDebit = "2012"
        , rtCredit = "1012"
        , rtTreatment = SettleOpenItem
        , rtReason = Just "未払金の一部支払"
        }


-- | 購入と支払を記録した帳簿。参照は最終状態での表示形式。
data Scenario = Scenario {
    scState :: BookState
    , scPurchase :: Text
    , scPayment :: Text
    , scPurchaseFact :: Text
    , scStalePurchase :: Text
    -- ^ 購入を記録した直後に応答された短縮 ID。支払の記録後には他の仕訳と衝突し得る
    }


scenario :: IO Scenario
scenario = do
    s <- bookCreated
    p <- expectCommitted (recordTransaction (envOn 2) s purchase)
    -- 記録した時点で一意な短縮 ID を正式な ID に確定させる（後で他の記録と衝突し得るため）
    purchaseEntry <-
        expectResolved (resolveEntry (bookLedger (committedState p)) (responseEntry (committedResponse p)))
    purchaseFact <-
        expectResolved (resolveFact (bookFacts (committedState p)) (responseFact (committedResponse p)))
    pay <- expectCommitted (recordTransaction (envOn 3) (committedState p) payment)
    paymentEntry <-
        expectResolved
            (resolveEntry (bookLedger (committedState pay)) (responseEntry (committedResponse pay)))
    let
        final = committedState pay
    pure
        Scenario {
            scState = final
            , scPurchase = displayEntryIn (bookLedger final) purchaseEntry
            , scPayment = displayEntryIn (bookLedger final) paymentEntry
            , scPurchaseFact = displayFactIn (bookFacts final) purchaseFact
            , scStalePurchase = responseEntry (committedResponse p)
            }


-- | 購入の未払金（貸方は 2 行目）に支払（借方は 1 行目）を 60,000 円充当する。
clearingRequest :: Scenario -> RecordClearingRequest
clearingRequest sc =
    ClearingRequest {
        crAccount = "2012"
        , crDate = fromGregorian 2027 2 28
        , crAllocations = [AllocationRequest (scPurchase sc <> "/2") (scPayment sc <> "/1") 60000]
        , crMemo = Nothing
        }


cleared :: IO (Scenario, Committed RecordClearingResponse)
cleared = do
    sc <- scenario
    c <- expectCommitted (recordClearing (envOn 4) (scState sc) (clearingRequest sc))
    pure (sc, c)


evidenceRequest :: Char -> RegisterEvidenceRequest
evidenceRequest c =
    EvidenceFileRequest {
        efHash = T.replicate 64 (T.singleton c)
        , efSize = 2048
        , efMediaType = "application/pdf"
        , efOriginalName = "invoice.pdf"
        , efKind = Invoice
        , efMethod = EmailAttachment
        , efSource = Just "billing@kizai.example"
        , efNote = Nothing
        , efScan = Nothing
        }


-- | 機材 100,000 円の購入という経済的事実の内容。
purchaseContent :: FactContentRequest
purchaseContent =
    FactContentRequest {
        fcKind = Purchase
        , fcDates = FactDates (fromGregorian 2027 2 10) Nothing Nothing Nothing Nothing
        , fcDescription = "機材の購入"
        , fcCounterparty = Nothing
        , fcAmount = 100000
        , fcItems = []
        , fcContract = Nothing
        }


-- | 経済的事実だけを手入力で記録する。後の記録と短縮 ID が衝突し得るので、正式な ID で返す。
recordedFact :: Word64 -> InitialFactStatus -> BookState -> IO (BookState, FactId)
recordedFact seed status s = do
    c <-
        expectCommitted
            (recordFact (envOn seed) s (RecordFactRequest Nothing purchaseContent status "請求書に基づき手入力"))
    i <-
        expectResolved
            (resolveFact (bookFacts (committedState c)) (responseRecordedFact (committedResponse c)))
    pure (committedState c, i)


-- | 事実を資産計上する判断（機材 / 未払金）。
capitalize :: Text -> DecisionRequest
capitalize fact =
    DecisionRequest {
        drSubjects = fact :| []
        , drKind = Recognition
        , drTreatment = CapitalizePPE
        , drOutcome =
            PostLines
                ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing Nothing Nothing
                    :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing]
                )
        , drReason = Just "事業用の機材として資産計上"
        , drBasisFacts = []
        , drEffectiveOn = fromGregorian 2027 2 10
        , drManual = False
        , drChange = Nothing
        , drPeriodEffects = []
        , drImpracticable = Nothing
        }


-- | 確定済みの事実に対する、資産計上の判断の提案。
proposed :: IO (BookState, FactId, DecisionId)
proposed = do
    (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
    c <-
        expectCommitted
            (proposeDecision (envOn 3) s (ProposeDecisionRequest (capitalize (displayFactIn (bookFacts s) fact))))
    d <-
        expectResolved
            (resolveDecision (bookDecisions (committedState c)) (responseProposedDecision (committedResponse c)))
    pure (committedState c, fact, d)


-- | 仕訳の誤りについての当期の誤謬の評価（報告版はまだない）。
errorAssessment :: Text -> AssessmentRequest
errorAssessment subject =
    AssessmentRequest
        ( ErrorRequest
            (subject :| [])
            Nothing
            (YesBecause "請求書は記帳時に手元にあった")
            (YesBecause "請求書の金額を確認できた")
            (NoBecause "転記の誤り")
            CurrentPeriodError
        )
        "請求書と仕訳の金額が違う"
        [IAS8]


-- | 購入の仕訳についての誤謬の評価の提案。
proposedAssessment :: IO (BookState, AssessmentId)
proposedAssessment = do
    sc <- scenario
    c <-
        expectCommitted
            ( proposeAssessment
                (envOn 4)
                (scState sc)
                (ProposeAssessmentRequest (errorAssessment (scPurchase sc)))
            )
    i <-
        expectResolved
            ( resolveAssessment
                (bookAssessments (committedState c))
                (responseProposedAssessment (committedResponse c))
            )
    pure (committedState c, i)


-- | 確定した誤謬の評価。
confirmedAssessment :: IO (BookState, AssessmentId)
confirmedAssessment = do
    (s, i) <- proposedAssessment
    c <-
        expectCommitted
            (confirmAssessment (envOn 5) s (ConfirmAssessmentRequest (displayAssessmentIn (bookAssessments s) i)))
    pure (committedState c, i)


-- | 消耗品 3,000 円を現金で支払った手入力の仕訳下書き。
draftRequest :: CreateDraftJournalRequest
draftRequest =
    CreateDraftJournalRequest {
        cjKind = Regular
        , cjDate = fromGregorian 2027 2 15
        , cjDescription = "消耗品の購入"
        , cjLines =
            [ LineRequest "5110" Debit 3000 Nothing Nothing Nothing Nothing Nothing
            , LineRequest "1011" Credit 3000 Nothing Nothing Nothing Nothing Nothing
            ]
        , cjReason = "レシートに基づき手入力"
        }


-- | 手入力の仕訳下書きを作った帳簿と、その仕訳の正式な ID。
drafted :: IO (BookState, EntryId)
drafted = do
    s <- bookCreated
    c <- expectCommitted (createDraftJournal (envOn 2) s draftRequest)
    e <-
        expectResolved
            (resolveEntry (bookLedger (committedState c)) (responseDraftEntry (committedResponse c)))
    pure (committedState c, e)


-- | 銀行の明細（摘要・日付・残高・金額の順）の取込プロファイル。
bankProfile :: ProfileInput
bankProfile =
    ProfileInput {
        profileEncoding = Utf8
        , profileDelimiter = ','
        , profileHeaderRows = 1
        , profileDate = (Named "日付", YmdSlash)
        , profileAmount = Signed (Named "金額")
        , profileAmountFormat = AmountFormat True Minus
        , profileDescription = [Named "摘要"]
        , profileCounterparty = Nothing
        , profileReference = Nothing
        , profileBalance = Just (Named "残高")
        }


-- | 普通預金の明細の取込。行は購入代金の支払と利息の入金。
statementRequest :: [RawRow] -> ImportStatementRequest
statementRequest rows =
    ImportStatementRequest {
        isFile =
            (evidenceRequest 'c') {
                efKind = BankStatement
                , efMediaType = "text/csv"
                , efOriginalName = "bank.csv"
                }
        , isProfile = "bank"
        , isAccount = "1012"
        , isCoverage = Nothing
        , isHeaders = ["摘要", "日付", "残高", "金額"]
        , isRows = rows
        }


statementRows :: [RawRow]
statementRows =
    [ RawRow ["機材の代金", "2027/02/28", "940,000", "-60,000"]
    , RawRow ["利息", "2027/02/28", "940,001", "1"]
    ]


-- | 取込プロファイルを定義した帳簿。
profiled :: IO BookState
profiled = do
    s <- bookCreated
    committedState
        <$> expectCommitted (defineImportProfile (envOn 2) s (DefineImportProfileRequest "bank" bankProfile))


-- | 明細を取り込んだ帳簿と、観測情報の正式な ID（行の順）。
imported :: IO (BookState, [ObservationId])
imported = do
    s <- profiled
    c <- expectCommitted (importStatement (envOn 3) s (statementRequest statementRows))
    let
        after = committedState c
    observations <-
        traverse
            (expectResolved . resolveObservation (bookIngestion after))
            (responseObservations (committedResponse c))
    pure (after, observations)


expectCommitted :: Either AppError (Committed r) -> IO (Committed r)
expectCommitted = either (fail . ("expected commit, got: " <>) . show) pure


-- | 取り込んだ観測情報と、手入力の確定済みの事実。参照は最終状態での表示形式。
withFact :: IO (BookState, [Text], Text)
withFact = do
    (s, observations) <- imported
    (later, fact) <- recordedFact 4 AsConfirmed s
    pure
        ( later
        , map (displayObservationIn (bookIngestion later)) observations
        , displayFactIn (bookFacts later) fact
        )


-- | 観測情報の参照（最終状態での表示形式）。
observationRefs :: IO (BookState, [ObservationId], [Text])
observationRefs = do
    (s, observations) <- imported
    pure (s, observations, map (displayObservationIn (bookIngestion s)) observations)


-- | 購入と支払を記録した帳簿に、普通預金の明細を取り込む。参照は最終状態での表示形式。
data StatementScenario = StatementScenario {
    ssState :: BookState
    , ssImport :: Text
    , ssPaymentObservation :: Text
    , ssInterestObservation :: Text
    , ssPaymentLine :: Text
    -- ^ 支払の仕訳の普通預金の明細（貸方、2 行目）
    }


statementScenario :: IO StatementScenario
statementScenario = do
    sc <- scenario
    p <-
        expectCommitted
            (defineImportProfile (envOn 4) (scState sc) (DefineImportProfileRequest "bank" bankProfile))
    c <- expectCommitted (importStatement (envOn 5) (committedState p) (statementRequest statementRows))
    let
        after = committedState c
        ingestion = bookIngestion after
    batch <- expectResolved (resolveImport ingestion (responseImport (committedResponse c)))
    observations <-
        traverse
            (expectResolved . resolveObservation ingestion)
            (responseObservations (committedResponse c))
    payment' <- expectResolved (resolveEntry (bookLedger after) (scPayment sc))
    case observations of
        [paid, interest] ->
            pure
                StatementScenario {
                    ssState = after
                    , ssImport = displayImportIn ingestion batch
                    , ssPaymentObservation = displayObservationIn ingestion paid
                    , ssInterestObservation = displayObservationIn ingestion interest
                    , ssPaymentLine = displayEntryIn (bookLedger after) payment' <> "/2"
                    }
        _ -> fail "expected two observations"


-- | 購入の事実から機材を資源として登録し（2027-02-10 から使用）、その資源を明細に示した資産計上の判断に基づいて評価を始めた帳簿。
data AssetScenario = AssetScenario {
    asState :: BookState
    , asResource :: ResourceId
    , asPurchaseFact :: FactId
    }


resourceRequest :: Text -> RegisterResourceRequest
resourceRequest fact =
    RegisterResourceRequest {
        rgName = "撮影機材"
        , rgAcquiredOn = fromGregorian 2027 2 10
        , rgAvailableOn = Just (fromGregorian 2027 2 10)
        , rgSerialNumber = Just "SN-001"
        , rgFacts = [fact]
        }


valuationRequest :: Text -> Text -> EstablishValuationRequest
valuationRequest resource decision =
    EstablishValuationRequest {
        evResource = resource
        , evRecognition = decision
        , evAssetAccount = "1111"
        , evAccumulatedAccount = "1119"
        , evExpenseAccount = "5111"
        , evCost = 100000
        , evEstimate = EstimateRequest 60 0
        , evReason = "取得原価で計上し、5 年の定額法で償却"
        }


-- | 購入の事実・資源の登録・資産計上の判断（確定済みの仕訳）までの帳簿（評価は未開始）。envOn 2〜4 を使う。
registered :: IO (BookState, ResourceId, FactId, Text)
registered = do
    (bought, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
    let
        factRef = displayFactIn (bookFacts bought) fact
    r <- expectCommitted (registerResource (envOn 3) bought (resourceRequest factRef))
    let
        withResource = committedState r
    resource <-
        expectResolved (resolveResource (bookAssets withResource) (responseResource (committedResponse r)))
    let
        resourceRef = displayResourceIn (bookAssets withResource) resource
        capitalization =
            (capitalize (displayFactIn (bookFacts withResource) fact)) {
                drOutcome =
                    PostLines
                        ( LineRequest "1111" Debit 100000 Nothing Nothing Nothing (Just resourceRef) Nothing
                            :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing]
                        )
                }
    d <-
        expectCommitted
            ( recordDecision
                (envOn 4)
                withResource
                (RecordDecisionRequest capitalization (Just (JournalRequest "機材の購入" True)))
            )
    let
        after = committedState d
    decision <-
        expectResolved
            (resolveDecision (bookDecisions after) (responseRecordedDecision (committedResponse d)))
    pure (after, resource, fact, displayDecisionIn (bookDecisions after) decision)


-- | 評価を始めた機材。以後のテストは envOn 6 以降を使う。
valued :: IO AssetScenario
valued = do
    (s, resource, fact, decision) <- registered
    v <-
        expectCommitted
            ( establishValuation
                (envOn 5)
                s
                (valuationRequest (displayResourceIn (bookAssets s) resource) decision)
            )
    pure (AssetScenario (committedState v) resource fact)


-- | 承認が必要な検証をドメインに尋ね、すべてに理由を付けて締める（利用者の操作と同じ順）。
closedWithAcks :: ([AckRequest] -> Either AppError (Committed r)) -> IO (Committed r)
closedWithAcks attempt = case attempt [] of
    Right c -> pure c
    Left (Rejected [BookClosingError (Unacknowledged checks)]) ->
        expectCommitted (attempt [AckRequest (checkId c) "内容を確認済み" | c <- checks])
    Left e -> fail ("expected a close, got: " <> show e)


-- | 先頭の要素。空ならテスト失敗。
firstOf :: [a] -> IO a
firstOf = maybe (fail "expected at least one element") pure . foldr (const . Just) Nothing


expectResolved :: Show e => Either e a -> IO a
expectResolved = either (fail . show) pure


isRejected :: Either AppError a -> Bool
isRejected (Left (Rejected _)) = True
isRejected _ = False


-- | ドメインに届く前に止まった詰め替えの問題（なければ空）。
requestErrors :: Either AppError a -> [RequestError]
requestErrors (Left (InvalidRequest es)) = es
requestErrors _ = []


-- | 初期値の入力欄に、利用者の入力を重ねる（プレゼンテーション層のテスト用）。
filled :: Ord f => [(f, Text)] -> [(f, Text)] -> Form f
filled fields typed = Map.fromList typed `Map.union` Map.fromList fields


-- | 'purchase' と同じ取引を入力欄に打ち込んだもの。
purchaseTyped :: [(TransactionField, Text)]
purchaseTyped =
    [ (DateField, "2027-02-10")
    , (DescriptionField, "機材の購入")
    , (CounterpartyField, "機材商事")
    , (AmountField, "100,000")
    , (DebitField, "1111")
    , (CreditField, "2012")
    , (TreatmentField, "capitalize-ppe")
    , (ReasonField, "事業用の機材として資産計上")
    , (ManualReasonField, "請求書に基づき手入力")
    ]


-- | 知らせのどこかの行が語を含む。
mentions :: Text -> Notice -> Bool
mentions word = any (word `T.isInfixOf`) . noticeLines


{- | 規則の組の採用の検証に使う。版 @n@ の値が @rate@ の規則だけを持つ、版 @v@ の規則の組。
規則は検証のための架空のデータであり、実在の法令の値ではない。
-}
ruleSet :: Text -> Int -> Rational -> RuleSet
ruleSet v n rate =
    either (error . show) id $
        mkRuleSet
            (fromMaybe (error "fixture set version") (mkRuleSetVersion v))
            [ LegalRule {
                ruleId = fromMaybe (error "fixture rule id") (mkRuleId "test.rate")
                , ruleVersion = fromMaybe (error "fixture version") (mkRuleVersion n)
                , appliesTo = anyone
                , effective = EffectivePeriod (fromGregorian 2026 4 1) (fromGregorian 2026 10 1) Nothing
                , preconditions = []
                , value = Percentage rate
                , exceptions = []
                , evaluator = EvaluatorVersion 1
                , source =
                    Source
                        "国税庁"
                        "検証用の資料"
                        "https://www.nta.go.jp/example"
                        (fromGregorian 2025 4 1)
                        "第1条"
                        (Just (fromGregorian 2026 12 1))
                , review = PrimarySourceChecked
                }
            ]


-- | 取引先の入力（仕入先、登録番号あり）。
supplierRequest :: CounterpartyRequest
supplierRequest = CounterpartyRequest "機材商事" (Just "キザイショウジ") (Just "T1234567890123") (Counterparty.Supplier :| [])


-- | 取引先を 1 つ登録した帳簿と、その表示用の ID。
withSupplier :: IO (BookState, Text)
withSupplier = do
    s <- bookCreated
    c <-
        expectCommitted (registerCounterparty (envOn 2) s (RegisterCounterpartyRequest supplierRequest))
    pure (committedState c, responseCounterparty (committedResponse c))


-- | 仕訳辞書の入力（消耗品費／普通預金、金額は記帳時）。
templateRequest :: JournalTemplateRequest
templateRequest =
    JournalTemplateRequest
        "消耗品の購入"
        ["消耗品"]
        "消耗品の購入"
        ( TemplateLineRequest "5110" Nothing Nothing Debit Nothing
            :| [TemplateLineRequest "1012" Nothing Nothing Credit Nothing]
        )


-- | 仕訳辞書を 1 つ登録した帳簿と、その表示用の ID。
withTemplate :: IO (BookState, Text)
withTemplate = do
    s <- bookCreated
    c <-
        expectCommitted
            (registerJournalTemplate (envOn 2) s (RegisterJournalTemplateRequest templateRequest))
    pure (committedState c, responseJournalTemplate (committedResponse c))
