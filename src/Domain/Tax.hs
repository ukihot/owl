{- | 税務（設計書 6.16、FR-TAX-001〜004, 008, 010〜014）。

税務は財務会計から分けたコンテキストで、事実・仕訳・証憑・納税者を読むだけで、仕訳を生成しない（FR-TAX-001, FR-TAX-006）。
判定は、当時の課税期間の属性と、その課税期間に帳簿が採用した規則の組の版で行い、使った規則を記録する。
再評価は新しい判定として記録し、元の判定を 'Superseded' にして関係を残す（FR-TAX-014）。

仕入税額控除（FR-TAX-012・013）は、取引時点の登録状況（FR-TAX-010）で分ける。
登録済みなら適格請求書等保存方式、未登録なら経過措置の割合と上限を、規則のデータから読んで評価する。
登録状況・前提・計算方式が分からなければ要確認にし、控除できるとは判定しない。
'TaxAssessment' と 'TaxState' の構成子は公開しない。
-}
module Domain.Tax
    ( TaxAssessmentId
    , TaxCategory (..)
    , DeductionEligibility (..)
    , TaxBasis (..)
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxAssessment
    , taxAssessmentId
    , taxAssessmentInput
    , taxAssessmentBasis
    , taxAssessmentRules
    , taxAssessmentEvaluatedAt
    , taxAssessmentStatus
    , taxAssessmentDeduction
    , taxAssessmentDeductionRules
    , taxAssessmentRegistration
    , taxAssessmentCalculation
    , needsReview
    , qualifiedInvoiceRule
    , transitionalRule
    , transitionalCapRule
    , TaxState
    , emptyTaxState
    , findTaxAssessment
    , findTaxAssessmentsOf
    , allTaxAssessments
    , allRegistrationChecks
    , findRegistrationChecksOf
    , registrationStandingOn
    , TaxContext (..)
    , TaxCommand (..)
    , TaxEvent (..)
    , TaxError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.LegalRule
    ( Condition
    , EffectivePeriod (..)
    , LegalRule (..)
    , LegalRuleRef (..)
    , ReviewStatus (..)
    , RuleGap (..)
    , RuleId
    , RuleSet
    , RuleSetVersion
    , RuleValue (..)
    , Subject (..)
    , constantRuleId
    , ruleRef
    , ruleSetRules
    , selectRule
    , selectRuleOverlapping
    )
import Domain.Master.Counterparty (CounterpartyId, mkInvoiceRegistrationNumber)
import Domain.Shared.DateRange (containsDay, rangeEnd, rangeStart)
import Domain.Shared.Id
import Domain.Shared.Money
    ( Currency (..)
    , Money (..)
    , RoundingMethod
    , RoundingResult
    , calculateRounding
    , minor
    )
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef)
import Domain.Shared.Validation (check, toEither)
import Domain.Tax.Registration
    ( RegistrationCheck (..)
    , RegistrationCheckId
    , RegistrationStanding (..)
    , RegistrationStatus (..)
    , standingOn
    )
import Domain.Taxpayer
    ( ConsumptionTaxMethod (..)
    , ConsumptionTaxStatus (..)
    , PeriodProfile (..)
    , TaxPeriodId
    )


type TaxAssessmentId = Id 'KTaxAssessment


-- | 消費税の課税区分。
data TaxCategory = Taxable | NonTaxable | NotSubjectToTax | ExportExempt
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 仕入税額控除の判定（FR-TAX-012・013）。
'DeductionPartial' は経過措置の実効割合（上限で割った分を含む）と控除額。
分からないものは 'DeductionNeedsReview' にし、理由を持つ。
-}
data DeductionEligibility
    = DeductionNotEvaluated
    | DeductionEligible Money
    | DeductionPartial Rational Money
    | DeductionNotEligible
    | DeductionNeedsReview [Text]
    | -- | 簡易課税・2割／3割特例・免税事業者など、個別の控除判定の対象でない
      DeductionNotApplicable
    deriving stock (Data, Eq, Generic, Show)


-- | 判定の根拠となった規則。規則を選べなければその理由を持ち、判定は要確認になる。
data TaxBasis = RuleBasis LegalRuleRef | NoRuleBasis RuleGap
    deriving stock (Data, Eq, Generic, Show)


-- | 判定の内容。金額は書類の記載事項や利用者の判断から与える。
data TaxAssessmentInput = TaxAssessmentInput {
    taxSubject :: EntityRef
    , taxPeriod :: TaxPeriodId
    , taxEvidence :: [Id 'KEvidence]
    , taxCategory :: TaxCategory
    , taxRate :: Maybe Rational
    , taxableAmount :: Maybe Money
    , taxAmount :: Maybe Money
    , taxRule :: RuleId
    -- ^ 判定に使う規則
    , taxCounterparty :: Maybe CounterpartyId
    -- ^ 仕入先（仕入税額控除の判定で要る）
    , taxTransactionDay :: Maybe Day
    -- ^ 課税仕入れを行った日（同上）
    , taxSupplierTotal :: Maybe Money
    -- ^ その年又は事業年度における、同じ相手からの経過措置対象の課税仕入れの税込合計（今回分を含む）
    , taxAmountIncludedTotal :: Maybe Money
    -- ^ 今回の課税仕入れの税込金額
    , taxAnswers :: Maybe (Map Condition Bool)
    -- ^ 規則の前提への回答。未回答は要確認、否認は控除不可
    }
    deriving stock (Data, Eq, Generic, Show)


data TaxAssessmentStatus = CurrentAssessment | Superseded TaxAssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 新しい項目は 'Maybe' で持ち、旧形式の Tx（項目なし）を未評価として読めるようにする。
data TaxAssessment = TaxAssessment {
    storedId :: TaxAssessmentId
    , storedInput :: TaxAssessmentInput
    , storedBasis :: TaxBasis
    , storedRules :: RuleSetVersion
    , storedEvaluatedAt :: UTCTime
    , storedStatus :: TaxAssessmentStatus
    , storedDeduction :: Maybe DeductionEligibility
    , storedDeductionRules :: Maybe [LegalRuleRef]
    , storedRegistration :: Maybe RegistrationStanding
    , storedCalculation :: Maybe RoundingResult
    }
    deriving stock (Data, Eq, Generic, Show)


taxAssessmentId :: TaxAssessment -> TaxAssessmentId
taxAssessmentId = storedId


taxAssessmentInput :: TaxAssessment -> TaxAssessmentInput
taxAssessmentInput = storedInput


taxAssessmentBasis :: TaxAssessment -> TaxBasis
taxAssessmentBasis = storedBasis


-- | 判定に使った規則の組の版（過去の判定はこの版で再現する）。
taxAssessmentRules :: TaxAssessment -> RuleSetVersion
taxAssessmentRules = storedRules


taxAssessmentEvaluatedAt :: TaxAssessment -> UTCTime
taxAssessmentEvaluatedAt = storedEvaluatedAt


taxAssessmentStatus :: TaxAssessment -> TaxAssessmentStatus
taxAssessmentStatus = storedStatus


taxAssessmentDeduction :: TaxAssessment -> DeductionEligibility
taxAssessmentDeduction = fromMaybe DeductionNotEvaluated . storedDeduction


-- | 控除判定に使った規則（版・確認状態つき）。
taxAssessmentDeductionRules :: TaxAssessment -> [LegalRuleRef]
taxAssessmentDeductionRules = fromMaybe [] . storedDeductionRules


-- | 判定に用いた取引時点の登録状況。
taxAssessmentRegistration :: TaxAssessment -> Maybe RegistrationStanding
taxAssessmentRegistration = storedRegistration


-- | 丸め前の値・結果・方式（経過措置の計算で記録する）。
taxAssessmentCalculation :: TaxAssessment -> Maybe RoundingResult
taxAssessmentCalculation = storedCalculation


-- | 規則を選べない、下書きの規則による、または控除が要確認の判定は要確認。
needsReview :: TaxAssessment -> Bool
needsReview t =
    basisNeedsReview || deductionNeedsReview || any draftRef (taxAssessmentDeductionRules t)
    where
        basisNeedsReview = case storedBasis t of
            RuleBasis (LegalRuleRef _ _ PrimarySourceChecked) -> False
            _ -> True
        deductionNeedsReview = case taxAssessmentDeduction t of
            DeductionNeedsReview _ -> True
            _ -> False
        draftRef (LegalRuleRef _ _ reviewStatus) = reviewStatus /= PrimarySourceChecked


-- | 適格請求書等保存方式の控除の規則（消費税法第30条第7項）。
qualifiedInvoiceRule :: RuleId
qualifiedInvoiceRule = constantRuleId "consumption-tax.input-credit.qualified"


-- | 免税事業者等からの課税仕入れに係る経過措置の規則（平成28年改正法附則第52条・第53条）。
transitionalRule :: RuleId
transitionalRule = constantRuleId "consumption-tax.input-credit.transitional"


-- | 経過措置の相手別上限の規則（同上。課税期間の開始日で版を選ぶ）。
transitionalCapRule :: RuleId
transitionalCapRule = constantRuleId "consumption-tax.input-credit.transitional-cap"


data TaxState = TaxState {
    assessments :: Map TaxAssessmentId TaxAssessment
    , bySubject :: Map EntityRef [TaxAssessmentId]
    -- ^ 新しい判定が先頭
    , registrationChecks :: [RegistrationCheck]
    -- ^ 新しい確認が先頭（旧形式の Tx では空として読む）
    }
    deriving stock (Data, Eq, Generic, Show)


emptyTaxState :: TaxState
emptyTaxState = TaxState Map.empty Map.empty []


findTaxAssessment :: TaxAssessmentId -> TaxState -> Maybe TaxAssessment
findTaxAssessment i = Map.lookup i . assessments


-- | すべての税務判定（税務調査向け・専門家向けの出力用。順序は判定 ID の順）。
allTaxAssessments :: TaxState -> [TaxAssessment]
allTaxAssessments = Map.elems . assessments


-- | すべての登録状況の確認（新しい確認が先頭）。
allRegistrationChecks :: TaxState -> [RegistrationCheck]
allRegistrationChecks = registrationChecks


-- | 対象の判定（新しい判定が先頭）。
findTaxAssessmentsOf :: EntityRef -> TaxState -> [TaxAssessment]
findTaxAssessmentsOf ref s = [a | i <- Map.findWithDefault [] ref (bySubject s), Just a <- [Map.lookup i (assessments s)]]


-- | 取引先の登録状況の確認（新しい確認が先頭）。
findRegistrationChecksOf :: CounterpartyId -> TaxState -> [RegistrationCheck]
findRegistrationChecksOf counterparty =
    filter ((== counterparty) . checkCounterparty) . registrationChecks


-- | 最新の確認記録から、取引時点の登録状況を読む。記録がなければ不明。
registrationStandingOn :: Day -> CounterpartyId -> TaxState -> RegistrationStanding
registrationStandingOn day counterparty state = case findRegistrationChecksOf counterparty state of
    latest : _ -> standingOn day latest
    [] -> StandingUnknown


data TaxContext = TaxContext {
    subjectExists :: EntityRef -> Bool
    , evidenceExists :: Id 'KEvidence -> Bool
    , profileOf :: TaxPeriodId -> Maybe PeriodProfile
    , ruleSetOf :: RuleSetVersion -> Maybe RuleSet
    , counterpartyExists :: CounterpartyId -> Bool
    , methodOf :: TaxPeriodId -> Maybe ConsumptionTaxMethod
    -- ^ 課税期間の計算方式。未記録なら 'Nothing'（控除判定は要確認）
    , roundingFor :: TaxPeriodId -> RoundingMethod
    }


data TaxCommand
    = AssessTax TaxAssessmentId TaxAssessmentInput UTCTime
    | ReassessTax TaxAssessmentId TaxAssessmentId TaxAssessmentInput UTCTime Reason
    | CheckRegistration RegistrationCheck
    | AssessInputCredit TaxAssessmentId TaxAssessmentInput UTCTime
    | ReassessInputCredit TaxAssessmentId TaxAssessmentId TaxAssessmentInput UTCTime Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxEvent
    = TaxAssessed TaxAssessment
    | -- | 新しい判定と、置き換えた判定・理由
      TaxReassessed TaxAssessment TaxAssessmentId Reason
    | RegistrationChecked RegistrationCheck
    deriving stock (Data, Eq, Generic, Show)


data TaxError
    = DuplicateTaxAssessmentId TaxAssessmentId
    | TaxAssessmentNotFound TaxAssessmentId
    | AlreadySuperseded TaxAssessmentId
    | DifferentSubject TaxAssessmentId
    | SubjectNotFound EntityRef
    | EvidenceNotFound (Id 'KEvidence)
    | TaxPeriodNotFound TaxPeriodId
    | RuleSetNotAdopted RuleSetVersion
    | InvalidTaxRate
    | InvalidAmount
    | MissingCounterparty
    | MissingTransactionDay
    | TransactionDayOutsidePeriod Day
    | CounterpartyNotFound CounterpartyId
    | BlankRegistrationSource
    | InvalidRegistrationPeriod
    | DuplicateRegistrationCheckId RegistrationCheckId
    deriving stock (Data, Eq, Generic, Show)


decide :: TaxContext -> TaxCommand -> TaxState -> Either [TaxError] [TaxEvent]
decide context command state = case command of
    AssessTax i input at -> do
        assessment <- assess i input at
        pure [TaxAssessed assessment]
    ReassessTax i previous input at r -> reassess previous input r (assess i input at)
    CheckRegistration checkRecord -> do
        toEither $
            check
                (counterpartyExists context (checkCounterparty checkRecord))
                (CounterpartyNotFound (checkCounterparty checkRecord))
                *> check (not (T.null (T.strip (checkSource checkRecord)))) BlankRegistrationSource
                *> check (validPeriod (checkStatus checkRecord)) InvalidRegistrationPeriod
                *> check
                    (all ((/= checkId checkRecord) . checkId) (registrationChecks state))
                    (DuplicateRegistrationCheckId (checkId checkRecord))
        -- 形式の正否は申告を信用せず、ドメインで再計算する
        pure
            [ RegistrationChecked
                checkRecord {checkFormatValid = isJust (mkInvoiceRegistrationNumber (checkNumber checkRecord))}
            ]
    AssessInputCredit i input at -> do
        assessment <- assessCredit i input at
        pure [TaxAssessed assessment]
    ReassessInputCredit i previous input at r -> reassess previous input r (assessCredit i input at)
    where
        isJust = maybe False (const True)
        validPeriod = \case
            RegistrationActive from (Just lastDay) -> from <= lastDay
            _ -> True
        reassess previous input r assessed = case findTaxAssessment previous state of
            Nothing -> Left [TaxAssessmentNotFound previous]
            Just earlier -> do
                toEither $
                    check (taxAssessmentStatus earlier == CurrentAssessment) (AlreadySuperseded previous)
                        *> check (taxSubject (taxAssessmentInput earlier) == taxSubject input) (DifferentSubject previous)
                assessment <- assessed
                pure [TaxReassessed assessment previous r]
        common i input = do
            profile <-
                maybe (Left [TaxPeriodNotFound (taxPeriod input)]) Right (profileOf context (taxPeriod input))
            set <-
                maybe
                    (Left [RuleSetNotAdopted (profileRules profile)])
                    Right
                    (ruleSetOf context (profileRules profile))
            toEither $
                check (isNothing (findTaxAssessment i state)) (DuplicateTaxAssessmentId i)
                    *> check (subjectExists context (taxSubject input)) (SubjectNotFound (taxSubject input))
                    *> traverse_ (\e -> check (evidenceExists context e) (EvidenceNotFound e)) (taxEvidence input)
                    *> check (all (\r -> 0 <= r && r <= 1) (taxRate input)) InvalidTaxRate
                    *> check
                        ( all validAmount (taxableAmount input)
                            && all validAmount (taxAmount input)
                            && all validAmount (taxSupplierTotal input)
                            && all validAmount (taxAmountIncludedTotal input)
                        )
                        InvalidAmount
            pure (profile, set)
        validAmount m = currency m == JPY
        assess i input at = do
            (profile, set) <- common i input
            let
                range = profileRange profile
                subject = Subject (Just (profileTaxpayerType profile)) Nothing Nothing
                basis =
                    either NoRuleBasis (RuleBasis . ruleRef) $
                        selectRuleOverlapping set (taxRule input) subject (rangeStart range) (rangeEnd range)
            pure
                ( TaxAssessment
                    i
                    input
                    basis
                    (profileRules profile)
                    at
                    CurrentAssessment
                    (Just DeductionNotEvaluated)
                    (Just [])
                    Nothing
                    Nothing
                )
        assessCredit i input at = do
            (profile, set) <- common i input
            counterparty <- maybe (Left [MissingCounterparty]) Right (taxCounterparty input)
            day <- maybe (Left [MissingTransactionDay]) Right (taxTransactionDay input)
            toEither $
                check (counterpartyExists context counterparty) (CounterpartyNotFound counterparty)
                    *> check (containsDay (profileRange profile) day) (TransactionDayOutsidePeriod day)
            let
                standing = registrationStandingOn day counterparty state
                (deduction, refs, basis, calculation) =
                    evaluateCredit context set profile input day standing
            pure
                ( TaxAssessment
                    i
                    input
                    basis
                    (profileRules profile)
                    at
                    CurrentAssessment
                    (Just deduction)
                    (Just refs)
                    (Just standing)
                    calculation
                )


-- | 仕入税額控除の評価。分からないものは要確認にし、控除できるとは判定しない。
evaluateCredit
    :: TaxContext
    -> RuleSet
    -> PeriodProfile
    -> TaxAssessmentInput
    -> Day
    -> RegistrationStanding
    -> (DeductionEligibility, [LegalRuleRef], TaxBasis, Maybe RoundingResult)
evaluateCredit context set profile input day standing
    | profileConsumptionTax profile == ExemptBusiness = notApplicable
    | otherwise = case methodOf context (taxPeriod input) of
        Nothing -> review ["課税期間の計算方式が記録されていない"]
        Just SimplifiedTaxation -> notApplicable
        Just SpecialTwoTenths -> notApplicable
        Just SpecialThreeTenths -> notApplicable
        Just GeneralTaxation -> case taxAmount input of
            Nothing -> review ["仕入税額が記録されていない"]
            Just amount -> case standing of
                StandingUnknown -> review ["仕入先の登録状況が確認できていない"]
                StandingRegistered -> qualified amount
                StandingNotRegistered -> transitional amount
    where
        subject = Subject (Just (profileTaxpayerType profile)) Nothing Nothing
        answers = fromMaybe Map.empty (taxAnswers input)
        notApplicable = (DeductionNotApplicable, [], basisOf qualifiedInvoiceRule, Nothing)
        review notes = (DeductionNeedsReview notes, [], basisOf qualifiedInvoiceRule, Nothing)
        basisOf i = either NoRuleBasis (RuleBasis . ruleRef) (selectRule set i subject day)
        -- 前提への回答：否認があれば控除不可、未回答があれば要確認
        withPreconditions rule continue =
            let
                denied = [c | c <- preconditions rule, Map.lookup c answers == Just False]
                unanswered = [c | c <- preconditions rule, isNothing (Map.lookup c answers)]
            in
                if not (null denied)
                    then (DeductionNotEligible, [ruleRef rule], RuleBasis (ruleRef rule), Nothing)
                    else
                        if not (null unanswered)
                            then
                                ( DeductionNeedsReview ["規則の前提への回答がない"]
                                , [ruleRef rule]
                                , RuleBasis (ruleRef rule)
                                , Nothing
                                )
                            else continue
        qualified amount = case selectRule set qualifiedInvoiceRule subject day of
            Left gap -> (DeductionNeedsReview ["適格請求書等保存方式の規則を選べない"], [], NoRuleBasis gap, Nothing)
            Right rule ->
                withPreconditions
                    rule
                    (DeductionEligible amount, [ruleRef rule], RuleBasis (ruleRef rule), Nothing)
        transitional amount = case selectRule set transitionalRule subject day of
            Left gap
                | measureEnded -> (DeductionNotEligible, [], NoRuleBasis gap, Nothing)
                | otherwise ->
                    (DeductionNeedsReview ["経過措置の規則を選べない"], [], NoRuleBasis gap, Nothing)
            Right rule -> case value rule of
                Percentage rate ->
                    withPreconditions rule (capped rule rate amount)
                _ ->
                    ( DeductionNeedsReview ["経過措置の規則の値が割合でない"]
                    , [ruleRef rule]
                    , RuleBasis (ruleRef rule)
                    , Nothing
                    )
        -- 経過措置の全ての版が終わった後の取引は控除できない
        measureEnded =
            let
                versions = [r | r <- ruleSetRules set, ruleId r == transitionalRule]
            in
                not (null versions)
                    && all (\r -> maybe False (< day) (appliesUntil (effective r))) versions
        capped rule rate amount = case capFraction of
            Left note ->
                (DeductionNeedsReview [note], [ruleRef rule], RuleBasis (ruleRef rule), Nothing)
            Right (fraction, capRefs)
                | fraction <= 0 ->
                    (DeductionNotEligible, ruleRef rule : capRefs, RuleBasis (ruleRef rule), Nothing)
                | otherwise ->
                    let
                        effectiveRate = rate * fraction
                        (rounded, trace) =
                            calculateRounding
                                (roundingFor context (taxPeriod input))
                                (fromIntegral (minor amount) * effectiveRate)
                    in
                        ( DeductionPartial effectiveRate (Money JPY rounded)
                        , ruleRef rule : capRefs
                        , RuleBasis (ruleRef rule)
                        , Just trace
                        )
        -- 上限のうち今回分が占める割合。上限の規則が課税期間の開始日に効いていなければ上限なし。
        capFraction :: Either Text (Rational, [LegalRuleRef])
        capFraction = case selectRule set transitionalCapRule subject (rangeStart (profileRange profile)) of
            Right capRule -> case value capRule of
                AmountCap limit -> case (taxSupplierTotal input, taxAmountIncludedTotal input) of
                    (Just total, Just included)
                        | minor included <= 0 || minor total < minor included ->
                            Left "相手別合計と今回分の税込金額が合わない"
                        | otherwise ->
                            Right
                                ( clamp
                                    ( (fromIntegral (minor limit) - fromIntegral (minor total - minor included))
                                        / fromIntegral (minor included)
                                    )
                                , [ruleRef capRule]
                                )
                    _ -> Left "上限の判定に要る相手別合計が記録されていない"
                _ -> Left "上限の規則の値が金額でない"
            Left (NoRuleFor _ _)
                | null capVersions -> Left "経過措置の上限の規則が規則の組にない"
                | rangeStart (profileRange profile) < minimum (map (appliesFrom . effective) capVersions) ->
                    Right (1, [])
                | otherwise -> Left "経過措置の上限の規則を選べない"
            Left _ -> Left "経過措置の上限の規則を選べない"
            where
                capVersions = [r | r <- ruleSetRules set, ruleId r == transitionalCapRule]
                clamp x = max 0 (min 1 x)


applyEvent :: TaxState -> TaxEvent -> TaxState
applyEvent s = \case
    TaxAssessed a -> insert a s
    TaxReassessed a previous r ->
        insert
            a
            s {
                assessments =
                    Map.adjust (\old -> old {storedStatus = Superseded (taxAssessmentId a) r}) previous (assessments s)
                }
    RegistrationChecked c -> s {registrationChecks = c : registrationChecks s}
    where
        insert a st =
            st {
                assessments = Map.insert (taxAssessmentId a) a (assessments st)
                , bySubject =
                    Map.insertWith (<>) (taxSubject (taxAssessmentInput a)) [taxAssessmentId a] (bySubject st)
                }
