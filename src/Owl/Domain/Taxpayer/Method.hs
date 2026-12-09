{- | 消費税の計算方式と、その適用可否の評価（設計書 6.18.2, FR-TXP-004）。

規則の値（上限・控除の割合・適用期間）は規則のデータが持ち、ここには識別子だけを置く。
-}
module Owl.Domain.Taxpayer.Method
    ( ConsumptionTaxMethod (..)
    , MethodAnswers
    , Unmet (..)
    , Unresolved (..)
    , MethodEligibility (..)
    , MethodSelection (..)
    , TaxPeriodMethod (..)
    , simplifiedLimitRule
    , smallBusinessLimitRule
    , twoTenthsRule
    , threeTenthsRule
    , assessMethod
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.LegalRule
    ( Condition
    , LegalRule (..)
    , LegalRuleRef
    , ReviewStatus (..)
    , RuleGap (..)
    , RuleId
    , RuleSet
    , RuleSetVersion
    , RuleValue (..)
    , Subject (..)
    , appliesTo
    , constantRuleId
    , forTaxpayers
    , ruleRef
    , ruleSetRules
    , selectRuleOverlapping
    )
import Owl.Domain.Shared.DateRange (rangeEnd, rangeStart)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Money (..))
import Owl.Domain.Taxpayer.Profile

import Owl.Domain.LegalRule qualified as LegalRule


-- | 消費税の計算方式（内部モデル上の分類。適用できることは表さない）。
data ConsumptionTaxMethod
    = GeneralTaxation
    | SimplifiedTaxation
    | SpecialTwoTenths
    | SpecialThreeTenths
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 規則の前提（利用者の申告が必要な条件）への回答。
type MethodAnswers = Map Condition Bool


-- | 満たしていない条件。
data Unmet
    = ExemptForPeriod
    | InvoiceNotRegistered
    | -- | 基準期間の値と上限
      ExceedsLimit Money Money
    | ConditionNotMet Condition
    | OutsideApplicablePeriod RuleId
    | NotForTaxpayerType RuleId
    deriving stock (Data, Eq, Generic, Show)


-- | 判断できない条件（判定は要確認）。
data Unresolved
    = RuleUnavailable RuleGap
    | BaseTaxableSalesUnknown
    | ConditionUnanswered Condition
    | UnexpectedRuleValue RuleId
    deriving stock (Data, Eq, Generic, Show)


-- | 計算方式の適用可否の評価（6.18.2）。使った規則の参照を必ず持つ。
data MethodEligibility
    = Eligible [LegalRuleRef] [Condition]
    | NotEligible [LegalRuleRef] [Unmet]
    | MethodNeedsReview [LegalRuleRef] [Unresolved]
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が採用する方式と、前提への回答・届出書等。
data MethodSelection = MethodSelection
    { selectedMethod :: ConsumptionTaxMethod
    , selectionAnswers :: MethodAnswers
    , selectionAppliedOn :: Maybe Day
    , selectionElection :: Maybe (Id 'KEvidence)
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 課税期間ごとの計算方式の記録（TP4：採用した方式と評価の両方を持つ）。
data TaxPeriodMethod = TaxPeriodMethod
    { methodPeriod :: TaxPeriodId
    , methodSelection :: MethodSelection
    , methodEligibility :: MethodEligibility
    , methodRules :: RuleSetVersion
    }
    deriving stock (Data, Eq, Generic, Show)


-- * 規則の識別子（値は規則のデータが持つ）


-- | 簡易課税制度：基準期間の課税売上高の上限（'Threshold'）。前提に届出書の提出を持つ。
simplifiedLimitRule :: RuleId
simplifiedLimitRule = constantRuleId "consumption-tax.simplified.base-sales-limit"


-- | 事業者免税点制度の基準期間の課税売上高の上限（'Threshold'）。2 割特例・3 割特例の判定に使う。
smallBusinessLimitRule :: RuleId
smallBusinessLimitRule = constantRuleId "consumption-tax.small-business.base-sales-limit"


-- | 2 割特例（'Percentage'：売上税額から控除する割合）。
twoTenthsRule :: RuleId
twoTenthsRule = constantRuleId "consumption-tax.special-two-tenths"


-- | 3 割特例（'Percentage'：売上税額から控除する割合）。
threeTenthsRule :: RuleId
threeTenthsRule = constantRuleId "consumption-tax.special-three-tenths"


-- * 適用可否の評価


-- | 一つの条件の評価。
data Outcome
    = Met [LegalRuleRef] [Condition]
    | Failed [LegalRuleRef] [Unmet]
    | Unknown [LegalRuleRef] [Unresolved]


{- | 計算方式の適用可否を、課税期間の属性と規則で評価する（6.18.2, FR-TXP-004）。

インボイスの登録だけを根拠に特例を適用可とはしない。基準期間の課税売上高・前提への回答が欠ければ要確認。
満たさない条件が一つでもあれば不可。
-}
assessMethod
    :: RuleSet -> PeriodProfile -> MethodAnswers -> ConsumptionTaxMethod -> MethodEligibility
assessMethod set p answers method
    | profileConsumptionTax p == ExemptBusiness = NotEligible [] [ExemptForPeriod]
    | otherwise = combine $ case method of
        GeneralTaxation -> []
        SimplifiedTaxation -> [withRule simplifiedLimitRule (\r -> belowLimit r <> preconditionsOf r)]
        SpecialTwoTenths -> special twoTenthsRule
        SpecialThreeTenths -> special threeTenthsRule
    where
        special i =
            [ withRule i (\r -> percentage r <> preconditionsOf r)
            , registered
            , withRule smallBusinessLimitRule belowLimit
            ]
        subject = Subject (Just (profileTaxpayerType p)) Nothing Nothing
        range = profileRange p
        withRule i k = case selectRuleOverlapping set i subject (rangeStart range) (rangeEnd range) of
            Right r -> k r
            Left gap@(NoRuleFor _ _) -> case knownOutside i of
                Just unmet -> Failed [] [unmet]
                Nothing -> Unknown [] [RuleUnavailable gap]
            Left gap -> Unknown [] [RuleUnavailable gap]
        -- 確認済みの規則がこの識別子で存在するのに選ばれないなら、対象外か適用期間外である
        knownOutside i = case [r | r <- ruleSetRules set, LegalRule.ruleId r == i, review r == PrimarySourceChecked] of
            [] -> Nothing
            rs
                | any overlaps rs -> Just (NotForTaxpayerType i)
                | otherwise -> Just (OutsideApplicablePeriod i)
        overlaps r =
            LegalRule.appliesFrom (LegalRule.effective r) <= rangeEnd range
                && maybe True (rangeStart range <=) (LegalRule.appliesUntil (LegalRule.effective r))
                && notElem (profileTaxpayerType p) (forTaxpayers (appliesTo r))
                && not (null (forTaxpayers (appliesTo r)))
        belowLimit r = case (value r, profileBaseTaxableSales p) of
            (Threshold limit, Just base)
                | currency base /= currency limit -> Unknown [ruleRef r] [UnexpectedRuleValue (LegalRule.ruleId r)]
                | minor base <= minor limit -> Met [ruleRef r] []
                | otherwise -> Failed [ruleRef r] [ExceedsLimit base limit]
            (Threshold _, Nothing) -> Unknown [ruleRef r] [BaseTaxableSalesUnknown]
            _ -> Unknown [ruleRef r] [UnexpectedRuleValue (LegalRule.ruleId r)]
        percentage r = case value r of
            Percentage _ -> Met [ruleRef r] []
            _ -> Unknown [ruleRef r] [UnexpectedRuleValue (LegalRule.ruleId r)]
        preconditionsOf r = foldMap (answer (ruleRef r)) (LegalRule.preconditions r)
        answer ref c = case Map.lookup c answers of
            Just True -> Met [ref] [c]
            Just False -> Failed [ref] [ConditionNotMet c]
            Nothing -> Unknown [ref] [ConditionUnanswered c]
        registered = case profileInvoice p of
            Registered _ since | since <= rangeEnd range -> Met [] []
            _ -> Failed [] [InvoiceNotRegistered]


instance Semigroup Outcome where
    Failed r1 u1 <> other = Failed (r1 <> refsOf other) (u1 <> unmetOf other)
    other <> Failed r2 u2 = Failed (refsOf other <> r2) (unmetOf other <> u2)
    Unknown r1 x1 <> other = Unknown (r1 <> refsOf other) (x1 <> unresolvedOf other)
    other <> Unknown r2 x2 = Unknown (refsOf other <> r2) (unresolvedOf other <> x2)
    Met r1 c1 <> Met r2 c2 = Met (r1 <> r2) (c1 <> c2)


instance Monoid Outcome where
    mempty = Met [] []


refsOf :: Outcome -> [LegalRuleRef]
refsOf = \case
    Met r _ -> r
    Failed r _ -> r
    Unknown r _ -> r


unmetOf :: Outcome -> [Unmet]
unmetOf = \case
    Failed _ u -> u
    _ -> []


unresolvedOf :: Outcome -> [Unresolved]
unresolvedOf = \case
    Unknown _ x -> x
    _ -> []


combine :: [Outcome] -> MethodEligibility
combine outcomes = case mconcat outcomes of
    Met refs conditions -> Eligible (dedupe refs) conditions
    Failed refs unmet -> NotEligible (dedupe refs) unmet
    Unknown refs unresolved -> MethodNeedsReview (dedupe refs) unresolved
    where
        dedupe = foldr (\r rs -> if r `elem` rs then rs else r : rs) []
