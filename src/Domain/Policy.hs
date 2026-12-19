-- | 帳簿に採用した会計方針とその有効日・版（設計書 6.6、付録B）。
module Domain.Policy
    ( Treatment (..)
    , FrameworkRef (..)
    , ComplianceClaim (..)
    , policyFramework
    , complianceClaim
    , MeasurementBasis (..)
    , StandardRef (..)
    , DepreciationMethod (..)
    , DepreciationStart (..)
    , DepreciationDefaults (..)
    , EvidenceRule (..)
    , PolicyTransition (..)
    , PolicyContent (..)
    , policyDecisionRules
    , Side (..)
    , RuleCondition (..)
    , RuleLineTemplate (..)
    , RuleOutcome (..)
    , DecisionRule (..)
    , RuleInput (..)
    , ProposedDecision (..)
    , RuleApplication (..)
    , applyRules
    , defaultPolicyId
    , defaultPolicyContent
    , PolicyVersion
    , versionRef
    , versionContent
    , versionEffectiveFrom
    , versionReason
    , PolicyState
    , emptyPolicyState
    , findPolicyVersion
    , allPolicyVersions
    , applicablePolicy
    , policyVersionsDuring
    , PolicyCommand (..)
    , PolicyEvent (..)
    , PolicyError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.List (group, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Account (AccountId, Side (..), SubaccountId)
import Domain.Fact (FactContent (..), FactKind)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.DateRange (DateRange, containsDay, rangeStart)
import Domain.Shared.Id (PolicyId, PolicyRef (..), defaultPolicyId)
import Domain.Shared.Money
import Domain.Shared.Reason
import Domain.Shared.Validation


data Treatment
    = Expense
    | CapitalizePPE
    | RecognizePayable
    | RecognizeReceivable
    | RecognizeRevenue
    | SettleOpenItem
    | TransferFunds
    | OwnerEquity
    | Borrow
    | Repay
    | NoEntry
    | Depreciate
    | Dispose
    | OtherTreatment Text
    deriving stock (Data, Eq, Generic, Ord, Show)


data FrameworkRef = FullIFRS
    deriving stock (Data, Eq, Generic, Show)


data ComplianceClaim = NotClaimed
    deriving stock (Data, Eq, Generic, Show)


policyFramework :: FrameworkRef
policyFramework = FullIFRS


complianceClaim :: ComplianceClaim
complianceClaim = NotClaimed


data MeasurementBasis = HistoricalCost
    deriving stock (Data, Eq, Generic, Show)


data StandardRef = ConceptualFramework | IAS1 | IAS8 | IAS16 | IFRS15
    deriving stock (Data, Eq, Generic, Show)


data DepreciationMethod = StraightLine
    deriving stock (Data, Eq, Generic, Show)


data DepreciationStart = FromAvailableMonth
    deriving stock (Data, Eq, Generic, Show)


data DepreciationDefaults = DepreciationDefaults DepreciationMethod DepreciationStart Money
    deriving stock (Data, Eq, Generic, Show)


data EvidenceRule = EvidenceRule {
    requiresManualFactEvidence :: Bool
    , requiresOpeningEvidence :: Bool
    , requiresManualJournalEvidence :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data PolicyTransition = Prospective | Retrospective
    deriving stock (Data, Eq, Generic, Show)


data PolicyContent = PolicyContent {
    policyTransition :: PolicyTransition
    , policyRounding :: RoundingMethod
    , capitalizationThreshold :: Money
    , measurementBasis :: MeasurementBasis
    , standardReferences :: Map Treatment [StandardRef]
    , depreciationDefaults :: DepreciationDefaults
    , supportedTreatments :: Set Treatment
    , evidenceRule :: EvidenceRule
    , policyRules :: Maybe [DecisionRule]
    -- ^ 利用者定義の判断規則（6.7.5）。旧形式の Tx では項目なしを規則なしとして読む
    }
    deriving stock (Data, Eq, Generic, Show)


defaultPolicyContent :: PolicyContent
defaultPolicyContent =
    PolicyContent {
        policyTransition = Prospective
        , policyRounding = Down
        , capitalizationThreshold = Money JPY 100_000
        , measurementBasis = HistoricalCost
        , standardReferences =
            Map.fromList
                [ (Expense, [ConceptualFramework])
                , (CapitalizePPE, [ConceptualFramework, IAS16])
                , (RecognizePayable, [ConceptualFramework])
                , (RecognizeReceivable, [ConceptualFramework])
                , (RecognizeRevenue, [ConceptualFramework, IFRS15])
                , (NoEntry, [ConceptualFramework])
                , (Depreciate, [IAS16, IAS8])
                , (Dispose, [IAS16])
                ]
        , depreciationDefaults = DepreciationDefaults StraightLine FromAvailableMonth (Money JPY 0)
        , supportedTreatments =
            Set.fromList
                [ Expense
                , CapitalizePPE
                , RecognizePayable
                , RecognizeReceivable
                , RecognizeRevenue
                , SettleOpenItem
                , TransferFunds
                , OwnerEquity
                , Borrow
                , Repay
                , NoEntry
                , Depreciate
                , Dispose
                ]
        , evidenceRule = EvidenceRule True True True
        , policyRules = Nothing
        }


-- | 方針に含まれる判断規則（規則なしは空）。
policyDecisionRules :: PolicyContent -> [DecisionRule]
policyDecisionRules = maybe [] id . policyRules


{- | 判断規則の条件（6.7.5）。'Nothing' の条件は限定しない。
汎用ルールエンジン（任意の式・スクリプト）は作らず、この宣言だけを扱う。
-}
data RuleCondition = RuleCondition {
    rcFactKind :: Maybe FactKind
    , rcCounterparty :: Maybe CounterpartyId
    , rcDescriptionContains :: Maybe Text
    , rcMinAmount :: Maybe Money
    , rcMaxAmount :: Maybe Money
    , rcSourceAccount :: Maybe AccountId
    -- ^ 観測元口座
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 明細の雛形。金額は事実の金額に割合を掛けて決まる（借方・貸方それぞれ合計 1）。
data RuleLineTemplate = RuleLineTemplate {
    rltAccount :: AccountId
    , rltSubaccount :: Maybe SubaccountId
    , rltSide :: Side
    , rltShare :: Rational
    }
    deriving stock (Data, Eq, Generic, Show)


data RuleOutcome = RuleOutcome {
    roTreatment :: Treatment
    , roLines :: [RuleLineTemplate]
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 利用者定義の判断規則（6.7.5、FR-DEC-013）。会計方針の版の一部であり、
追加・変更は方針の新しい版になる。
'drAutoConfirm' は利用者が明示的に有効化した印だが、提案の確定は行わない
（確定は利用者の確認による。yu レビュー待ち）。
-}
data DecisionRule = DecisionRule {
    drId :: Text
    , drVersion :: Int
    , drWhen :: RuleCondition
    , drPropose :: RuleOutcome
    , drAutoConfirm :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則を当てはめる入力。観測元口座は事実そのものにはないため、読み取り側が渡す。
data RuleInput = RuleInput {
    riFact :: FactContent
    , riSourceAccount :: Maybe AccountId
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 規則による提案。確定ではなく、利用者の確認を待つ。
data ProposedDecision = ProposedDecision {
    pdRuleId :: Text
    , pdRuleVersion :: Int
    , pdTreatment :: Treatment
    , pdLines :: [(AccountId, Maybe SubaccountId, Side, Money)]
    , pdAutoConfirm :: Bool
    , pdActor :: Actor
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 複数の規則が当てはまる場合は提案を作らず、利用者に選ばせる（6.7.5）。
data RuleApplication
    = NoRuleMatched
    | SingleProposal ProposedDecision
    | MultipleRulesMatched [Text]
    deriving stock (Data, Eq, Generic, Show)


{- | 判断規則の適用（純粋・決定論的。規則の並び順によらない、P-16）。
同一性判定と消込には使わない。金額が正でない事実には提案を作らない。
-}
applyRules :: PolicyVersion -> RuleInput -> RuleApplication
applyRules version input
    | minor (amount fact) <= 0 = NoRuleMatched
    | otherwise = case sortOn (\r -> (drId r, drVersion r)) matched of
        [] -> NoRuleMatched
        [rule] -> SingleProposal (propose rule)
        many -> MultipleRulesMatched (sort (map drId many))
    where
        fact = riFact input
        matched =
            [ r
            | r <- policyDecisionRules (versionContent version)
            , roTreatment (drPropose r) `Set.member` supportedTreatments (versionContent version)
            , matches (drWhen r)
            ]
        matches c =
            maybe True (== kind fact) (rcFactKind c)
                && maybe True (\cp -> counterparty fact == Just cp) (rcCounterparty c)
                && maybe True (`T.isInfixOf` description fact) (rcDescriptionContains c)
                && maybe True (\m -> minor (amount fact) >= minor m) (rcMinAmount c)
                && maybe True (\m -> minor (amount fact) <= minor m) (rcMaxAmount c)
                && maybe True (\a -> riSourceAccount input == Just a) (rcSourceAccount c)
        propose rule =
            ProposedDecision {
                pdRuleId = drId rule
                , pdRuleVersion = drVersion rule
                , pdTreatment = roTreatment (drPropose rule)
                , pdLines = allocate (roLines (drPropose rule))
                , pdAutoConfirm = drAutoConfirm rule
                , pdActor = Rule (drId rule) (drVersion rule)
                }
        -- 割合で割り、端数は各側の最後の明細に寄せて借方・貸方を一致させる
        allocate templates =
            let
                total = minor (amount fact)
                withAmounts side =
                    let
                        lines' = [t | t <- templates, rltSide t == side]
                        floored = [floor (fromIntegral total * rltShare t) | t <- lines']
                        remainder = total - sum floored
                    in
                        [ (rltAccount t, rltSubaccount t, side, Money (currency (amount fact)) n)
                        | (t, n) <- zip lines' (adjustLast remainder floored)
                        ]
                adjustLast _ [] = []
                adjustLast r [x] = [x + r]
                adjustLast r (x : xs) = x : adjustLast r xs
            in
                withAmounts Debit <> withAmounts Credit


data PolicyVersion = PolicyVersion PolicyRef Day PolicyContent Reason
    deriving stock (Data, Eq, Generic, Show)


versionRef :: PolicyVersion -> PolicyRef
versionRef (PolicyVersion ref _ _ _) = ref


versionContent :: PolicyVersion -> PolicyContent
versionContent (PolicyVersion _ _ contents _) = contents


versionEffectiveFrom :: PolicyVersion -> Day
versionEffectiveFrom (PolicyVersion _ date _ _) = date


versionReason :: PolicyVersion -> Reason
versionReason (PolicyVersion _ _ _ reason) = reason


newtype PolicyState = PolicyState (Map Day PolicyVersion)
    deriving stock (Data, Eq, Generic, Show)


emptyPolicyState :: PolicyState
emptyPolicyState = PolicyState Map.empty


findPolicyVersion :: PolicyRef -> PolicyState -> Maybe PolicyVersion
findPolicyVersion ref (PolicyState versions) = find ((== ref) . versionRef) versions


-- | 採用した方針の全版（有効日の順）。説明系の読み取りモデルが使う。
allPolicyVersions :: PolicyState -> [PolicyVersion]
allPolicyVersions (PolicyState versions) = Map.elems versions


applicablePolicy :: Day -> PolicyState -> Maybe PolicyVersion
applicablePolicy date (PolicyState versions) = snd <$> Map.lookupLE date versions


policyVersionsDuring :: DateRange -> PolicyState -> [PolicyVersion]
policyVersionsDuring range (PolicyState versions) =
    maybe [] (pure . snd) (Map.lookupLE start versions)
        <> [version | (date, version) <- Map.toList versions, date > start, containsDay range date]
    where
        start = rangeStart range


data PolicyCommand = AdoptPolicyVersion PolicyId PolicyContent Day Reason
    deriving stock (Data, Eq, Generic, Show)


newtype PolicyEvent = PolicyVersionAdopted PolicyVersion
    deriving stock (Data, Eq, Generic, Show)


data PolicyError
    = PolicyDateNotIncreasing Day
    | PolicyDateInClosedPeriod Day
    | NegativeCapitalizationThreshold
    | NegativeDefaultResidual
    | -- | 判断規則の不備（規則 ID）
      InvalidDecisionRule Text
    deriving stock (Data, Eq, Generic, Show)


decide :: Maybe Day -> PolicyCommand -> PolicyState -> Either [PolicyError] [PolicyEvent]
decide closedThrough (AdoptPolicyVersion i contents effectiveFrom reason) state =
    (: []) . PolicyVersionAdopted
        <$> toEither (adoptPolicyVersion closedThrough state i contents effectiveFrom reason)


adoptPolicyVersion
    :: Maybe Day
    -> PolicyState
    -> PolicyId
    -> PolicyContent
    -> Day
    -> Reason
    -> Validation [PolicyError] PolicyVersion
adoptPolicyVersion closedThrough (PolicyState versions) i contents effectiveFrom reason =
    PolicyVersion (PolicyRef i nextVersion) effectiveFrom contents reason
        <$ ( maybe
                (ok ())
                (\closed -> check (effectiveFrom > closed) (PolicyDateInClosedPeriod closed))
                closedThrough
                *> maybe
                    (ok ())
                    (\(latest, _) -> check (effectiveFrom > latest) (PolicyDateNotIncreasing latest))
                    (Map.lookupMax versions)
                *> check (minor (capitalizationThreshold contents) >= 0) NegativeCapitalizationThreshold
                *> check (minor residual >= 0) NegativeDefaultResidual
                *> traverse_
                    (\r -> check (validRule contents r) (InvalidDecisionRule (drId r)))
                    (policyDecisionRules contents)
                *> check
                    (all ((== 1) . length) (group (sort [(drId r, drVersion r) | r <- policyDecisionRules contents])))
                    (InvalidDecisionRule "duplicate")
           )
    where
        DepreciationDefaults _ _ residual = depreciationDefaults contents
        previous = find belongsToPolicy (map snd (Map.toDescList versions))
        belongsToPolicy version = case versionRef version of PolicyRef policyId _ -> policyId == i
        nextVersion = case versionRef <$> previous of
            Nothing -> 1
            Just (PolicyRef _ n) -> n + 1


-- | 判断規則の検証。処理区分が方針の supported に含まれない規則は受け付けない（6.7.5）。
validRule :: PolicyContent -> DecisionRule -> Bool
validRule contents rule =
    not (T.null (T.strip (drId rule)))
        && drVersion rule >= 1
        && roTreatment (drPropose rule) `Set.member` supportedTreatments contents
        && not (null (roLines (drPropose rule)))
        && all (\l -> 0 < rltShare l && rltShare l <= 1) (roLines (drPropose rule))
        && shareOf Debit == 1
        && shareOf Credit == 1
        && maybe True (not . T.null . T.strip) (rcDescriptionContains (drWhen rule))
        && case (rcMinAmount (drWhen rule), rcMaxAmount (drWhen rule)) of
            (Just lo, Just hi) -> minor lo <= minor hi
            _ -> True
    where
        shareOf side = sum [rltShare l | l <- roLines (drPropose rule), rltSide l == side]


applyEvent :: PolicyState -> PolicyEvent -> PolicyState
applyEvent (PolicyState versions) (PolicyVersionAdopted version) =
    PolicyState (Map.insert (versionEffectiveFrom version) version versions)
