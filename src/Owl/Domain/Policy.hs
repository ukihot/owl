-- | 帳簿に採用した会計方針とその有効日・版（設計書 6.6、付録B）。
module Owl.Domain.Policy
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
import Data.Foldable (find)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Shared.DateRange (DateRange, containsDay, rangeStart)
import Owl.Domain.Shared.Id (PolicyId, PolicyRef (..), defaultPolicyId)
import Owl.Domain.Shared.Money
import Owl.Domain.Shared.Reason
import Owl.Domain.Shared.Validation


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


data EvidenceRule = EvidenceRule
    { requiresManualFactEvidence :: Bool
    , requiresOpeningEvidence :: Bool
    , requiresManualJournalEvidence :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data PolicyTransition = Prospective | Retrospective
    deriving stock (Data, Eq, Generic, Show)


data PolicyContent = PolicyContent
    { policyTransition :: PolicyTransition
    , policyRounding :: RoundingMethod
    , capitalizationThreshold :: Money
    , measurementBasis :: MeasurementBasis
    , standardReferences :: Map Treatment [StandardRef]
    , depreciationDefaults :: DepreciationDefaults
    , supportedTreatments :: Set Treatment
    , evidenceRule :: EvidenceRule
    }
    deriving stock (Data, Eq, Generic, Show)


defaultPolicyContent :: PolicyContent
defaultPolicyContent =
    PolicyContent
        { policyTransition = Prospective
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
        }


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
           )
    where
        DepreciationDefaults _ _ residual = depreciationDefaults contents
        previous = find belongsToPolicy (map snd (Map.toDescList versions))
        belongsToPolicy version = case versionRef version of PolicyRef policyId _ -> policyId == i
        nextVersion = case versionRef <$> previous of
            Nothing -> 1
            Just (PolicyRef _ n) -> n + 1


applyEvent :: PolicyState -> PolicyEvent -> PolicyState
applyEvent (PolicyState versions) (PolicyVersionAdopted version) =
    PolicyState (Map.insert (versionEffectiveFrom version) version versions)
