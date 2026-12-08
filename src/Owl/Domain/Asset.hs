{-# LANGUAGE OverloadedRecordDot #-}

-- | 固定資産の取得、見積り、定額法による償却と処分（設計書 6.15）。
module Owl.Domain.Asset
    ( ResourceId
    , ResourceInput (..)
    , EconomicResource
    , resourceId
    , resourceInput
    , AssetAccounts (..)
    , DisposalAccounts (..)
    , EstimateInput (..)
    , EstimateVersion
    , estimateBase
    , estimateDecision
    , estimateEffectiveFrom
    , AssetValuation
    , Disposal
    , valuationEstimates
    , valuationDisposal
    , ScheduledCharge (..)
    , calculateStraightLine
    , schedule
    , AssetContext (..)
    , AssetState
    , emptyAssets
    , findResource
    , allResources
    , findValuation
    , assetValuations
    , depreciationKey
    , carryingAmount
    , missingDepreciation
    , AssetCommand (..)
    , AssetEvent (..)
    , AssetEffect (..)
    , AssetError (..)
    , decide
    , applyEvent
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust)
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Time.Calendar (Day, addGregorianMonthsClip, fromGregorian, toGregorian)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Book.Account (AccountId, Side (..))
import Owl.Domain.Fact (FactId)
import Owl.Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (..), PeriodStatus (..))
import Owl.Domain.Shared.Actor (Actor (System))
import Owl.Domain.Shared.Change (ChangeCategory (EstimateChange))
import Owl.Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Owl.Domain.Shared.Validation

import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ledger.Journal qualified as Journal
import Owl.Domain.Policy qualified as Policy


type ResourceId = Id 'KResource


data ResourceInput = ResourceInput
    { resourceName :: Text
    , acquiredOn :: Day
    , availableOn :: Maybe Day
    , serialNumber :: Maybe Text
    , acquisitionFacts :: [FactId]
    }
    deriving stock (Data, Eq, Generic, Show)


data EconomicResource = EconomicResource ResourceId ResourceInput
    deriving stock (Data, Eq, Generic, Show)


resourceId :: EconomicResource -> ResourceId
resourceId (EconomicResource i _) = i


resourceInput :: EconomicResource -> ResourceInput
resourceInput (EconomicResource _ input) = input


data AssetAccounts = AssetAccounts AccountId AccountId AccountId
    deriving stock (Data, Eq, Generic, Show)


data DisposalAccounts = DisposalAccounts AccountId AccountId AccountId
    deriving stock (Data, Eq, Generic, Show)


data EstimateInput = EstimateInput Int Money deriving stock (Data, Eq, Generic, Show)


data EstimateVersion = EstimateVersion
    { carryingBase :: Money
    , estimateKey :: Decision.DecisionId
    , effectiveFrom :: Day
    , policyRef :: PolicyRef
    , roundingMethod :: RoundingMethod
    , estimateTerms :: EstimateInput
    }
    deriving stock (Data, Eq, Generic, Show)


estimateBase :: EstimateVersion -> Money
estimateBase = (.carryingBase)


estimateDecision :: EstimateVersion -> Decision.DecisionId
estimateDecision = (.estimateKey)


estimateEffectiveFrom :: EstimateVersion -> Day
estimateEffectiveFrom = (.effectiveFrom)


data Disposal = Disposal Day FactId Decision.DecisionId Journal.EntryId Money Reason
    deriving stock (Data, Eq, Generic, Show)


data AssetValuation = AssetValuation
    { valuedResource :: ResourceId
    , capitalization :: Decision.DecisionId
    , assetAccounts :: AssetAccounts
    , acquisitionCost :: Money
    , estimates :: NonEmpty EstimateVersion
    , disposal :: Maybe Disposal
    }
    deriving stock (Data, Eq, Generic, Show)


valuationEstimates :: AssetValuation -> [EstimateVersion]
valuationEstimates = NE.toList . (.estimates)


valuationDisposal :: AssetValuation -> Maybe Disposal
valuationDisposal = (.disposal)


data ScheduledCharge = ScheduledCharge
    { chargeMonth :: Day
    , chargeAmount :: Money
    , chargeCalculation :: Decision.Calculation
    }
    deriving stock (Data, Eq, Generic, Show)


calculateStraightLine
    :: RoundingMethod -> Day -> Money -> Money -> Int -> Either [AssetError] [ScheduledCharge]
calculateStraightLine rounding start base residual life =
    plannedCharges rounding start base residual life
        <$ toEither (validateEstimate base (EstimateInput life residual))


validateEstimate :: Money -> EstimateInput -> Validation [AssetError] ()
validateEstimate base (EstimateInput life residual) =
    check (life > 0) InvalidUsefulLife
        *> check (minor base >= 0) NegativeAssetBase
        *> check
            (currency residual == currency base && minor residual >= 0 && minor residual <= minor base)
            InvalidResidual


plannedCharges :: RoundingMethod -> Day -> Money -> Money -> Int -> [ScheduledCharge]
plannedCharges rounding start base residual life = go (monthStart start) (minor base - minor residual) life
    where
        go date remaining months
            | months <= 0 = []
            | otherwise =
                let
                    (roundedValue, trace) = calculateRounding rounding (remaining % fromIntegral months)
                    value = base {minor = roundedValue}
                    calculation =
                        Decision.Calculation
                            "Straight-line monthly depreciation"
                            [ ("carrying base", fromInteger (minor base))
                            , ("residual value", fromInteger (minor residual))
                            , ("remaining depreciable amount", fromInteger remaining)
                            , ("remaining months", fromIntegral months)
                            ]
                            ["Divide the remaining depreciable amount by the remaining months and round once."]
                            value
                            (Just trace)
                in
                    ScheduledCharge date value calculation
                        : go (addGregorianMonthsClip 1 date) (remaining - roundedValue) (months - 1)


monthStart :: Day -> Day
monthStart date = let (y, m, _) = toGregorian date in fromGregorian y m 1


schedule :: EconomicResource -> AssetValuation -> [ScheduledCharge]
schedule resource value =
    case (resourceInput resource).availableOn of
        Nothing -> []
        Just date -> takeWhile inService (versions date (reverse (valuationEstimates value)))
    where
        inService charge = case value.disposal of
            Just (Disposal date _ _ _ _ _) -> chargeMonth charge <= monthStart date
            Nothing -> True
        versions _ [] = []
        versions available (version : rest) = case rest of
            [] -> charges
            next : _ ->
                takeWhile ((< monthStart next.effectiveFrom) . chargeMonth) charges <> versions available rest
            where
                EstimateInput life residual = version.estimateTerms
                charges =
                    plannedCharges
                        version.roundingMethod
                        (max available version.effectiveFrom)
                        version.carryingBase
                        residual
                        life


data AssetContext = AssetContext
    { assetDecisionContext :: Decision.DecisionContext
    , assetDecisions :: Decision.DecisionState
    }


data AssetState = AssetState (Map ResourceId EconomicResource) (Map ResourceId AssetValuation)
    deriving stock (Data, Eq, Generic, Show)


emptyAssets :: AssetState
emptyAssets = AssetState Map.empty Map.empty


findResource :: ResourceId -> AssetState -> Maybe EconomicResource
findResource i (AssetState resources _) = Map.lookup i resources


allResources :: AssetState -> [EconomicResource]
allResources (AssetState resources _) = Map.elems resources


findValuation :: ResourceId -> AssetState -> Maybe AssetValuation
findValuation i (AssetState _ valuations) = Map.lookup i valuations


assetValuations :: AssetState -> [AssetValuation]
assetValuations (AssetState _ valuations) = Map.elems valuations


data AssetCommand
    = RegisterResource ResourceId ResourceInput
    | MarkAvailable ResourceId Day Reason
    | EstablishValuation
        ResourceId
        Decision.DecisionId
        Decision.DecisionId
        AssetAccounts
        Money
        EstimateInput
        Reason
    | ReviseEstimate ResourceId Decision.DecisionId Day EstimateInput Reason
    | RunDepreciation PeriodId Day (Map ResourceId (Decision.DecisionId, Journal.EntryId)) Bool
    | DisposeAsset
        ResourceId
        FactId
        Decision.DecisionId
        Journal.EntryId
        Day
        Money
        DisposalAccounts
        Reason
        Bool
    deriving stock (Data, Eq, Generic, Show)


data AssetEvent
    = ResourceRegistered EconomicResource
    | ResourceMadeAvailable ResourceId Day Reason
    | AssetValuationEstablished AssetValuation
    | AssetEstimateRevised ResourceId EstimateVersion
    | AssetDisposed ResourceId Disposal
    deriving stock (Data, Eq, Generic, Show)


data AssetEffect = AssetChanged AssetEvent | AssetDecisionEffect Decision.DecisionEffect
    deriving stock (Data, Eq, Generic, Show)


data AssetError
    = InvalidUsefulLife
    | NegativeAssetBase
    | InvalidResidual
    | DuplicateResourceId ResourceId
    | ResourceNotFound ResourceId
    | MissingResourceName
    | AvailableBeforeAcquisition
    | AlreadyAvailable ResourceId
    | InvalidAcquisitionFact FactId
    | ValuationAlreadyExists ResourceId
    | ValuationNotFound ResourceId
    | InvalidRecognition Decision.DecisionId
    | RecognitionCostMismatch
    | InvalidAssetAccounts
    | AssetPolicyUnavailable Day
    | AssetPeriodNotOpen Day
    | WrongDepreciationPeriod PeriodId Day
    | InvalidEstimateDate Day
    | MissingDepreciationIds ResourceId
    | AssetAlreadyDisposed ResourceId
    | InvalidDisposalFact FactId
    | InvalidDisposalDate Day
    | NegativeProceeds
    | DepreciationNotPosted ResourceId PeriodId
    | AssetDecisionError Decision.DecisionError
    | InvalidAssetJournalAmount
    deriving stock (Data, Eq, Generic, Show)


decide :: AssetContext -> AssetCommand -> AssetState -> Either [AssetError] [AssetEffect]
decide context command state = case command of
    RegisterResource i input ->
        changed (ResourceRegistered (EconomicResource i input))
            <$ toEither
                ( check (not (isJust (findResource i state))) (DuplicateResourceId i)
                    *> check (not (T.null (T.strip (resourceName input)))) MissingResourceName
                    *> validateAvailable input (availableOn input)
                    *> traverse_
                        ( \fact ->
                            check (factKindMatches fact [Fact.ResourceAcquisition, Fact.Purchase]) (InvalidAcquisitionFact fact)
                        )
                        (acquisitionFacts input)
                )
    MarkAvailable i date reason -> do
        resource <- requireResource i
        let
            input = resourceInput resource
        changed (ResourceMadeAvailable i date reason)
            <$ toEither
                (check (availableOn input == Nothing) (AlreadyAvailable i) *> validateAvailable input (Just date))
    EstablishValuation i recognition estimate accounts cost assumptions reason -> do
        resource <- requireResource i
        let
            input = resourceInput resource
        _ <-
            toEither
                ( check (not (isJust (findValuation i state))) (ValuationAlreadyExists i)
                    *> validateAssetAccounts posting accounts
                    *> validateRecognition context resource recognition accounts cost
                    *> validateEstimate cost assumptions
                )
        version <- makeEstimate context cost estimate (acquiredOn input) assumptions
        events <- recordEstimate context state i version Nothing reason
        let
            valuation =
                AssetValuation
                    { valuedResource = i
                    , capitalization = recognition
                    , assetAccounts = accounts
                    , acquisitionCost = cost
                    , estimates = version :| []
                    , disposal = Nothing
                    }
        pure (events <> changed (AssetValuationEstablished valuation))
    ReviseEstimate i estimate date assumptions reason -> do
        resource <- requireResource i
        valuation <- requireActiveValuation i
        let
            latest = NE.head valuation.estimates
        let
            postedBase = carryingAmount valuation ledger date
        _ <-
            toEither
                ( check
                    ( monthStart date > monthStart (estimateEffectiveFrom latest)
                        && date >= fromMaybe (acquiredOn (resourceInput resource)) (availableOn (resourceInput resource))
                    )
                    (InvalidEstimateDate date)
                    *> validateOpen posting date
                    *> check
                        ( not
                            (any ((== monthStart date) . monthStart . Journal.accountingDate) (postedDepreciations i ledger))
                        )
                        (InvalidEstimateDate date)
                    *> validateEstimate postedBase assumptions
                )
        version <- makeEstimate context postedBase estimate date assumptions
        events <- recordEstimate context state i version (Just (estimateDecision latest)) reason
        pure (events <> changed (AssetEstimateRevised i version))
    RunDepreciation period date ids post -> runDepreciation context state period date ids post
    DisposeAsset i fact decision entry date proceeds accounts reason post -> do
        resource <- requireResource i
        valuation <- requireActiveValuation i
        _ <-
            toEither
                ( check (factKindMatches fact [Fact.ResourceDisposal]) (InvalidDisposalFact fact)
                    *> check (date >= acquiredOn (resourceInput resource)) (InvalidDisposalDate date)
                    *> check (minor proceeds >= 0) NegativeProceeds
                    *> validateOpen posting date
                    *> validateDepreciationThrough posting ledger resource valuation date
                )
        let
            (cost, accumulated) = assetBalances valuation ledger date
        lines' <- disposalLines i valuation.assetAccounts accounts (minor proceeds) cost accumulated
        let
            input =
                systemDecision
                    (RefFact fact :| [RefResource i])
                    Decision.Recognition
                    Policy.Dispose
                    (Decision.Postings lines' Nothing)
                    (Just reason)
                    date
        events <-
            assetDecide
                context
                state
                ( Decision.RecordDecision
                    decision
                    input
                    (Just (Decision.JournalTarget entry Journal.ClosingAdjustment "固定資産の処分" post Nothing []))
                )
        pure (events <> changed (AssetDisposed i (Disposal date fact decision entry proceeds reason)))
    where
        changed = (: []) . AssetChanged
        posting = Decision.decisionPostingContext (assetDecisionContext context)
        ledger = Decision.decisionLedger (assetDecisionContext context)
        requireResource i = maybe (Left [ResourceNotFound i]) Right (findResource i state)
        requireActiveValuation i = case findValuation i state of
            Nothing -> Left [ValuationNotFound i]
            Just value
                | isJust (valuationDisposal value) -> Left [AssetAlreadyDisposed i]
                | otherwise -> Right value
        validateAvailable input = maybe (ok ()) (\date -> check (date >= acquiredOn input) AvailableBeforeAcquisition)
        factKindMatches i kinds = case Fact.findFact i (Decision.decisionFacts (assetDecisionContext context)) of
            Just fact ->
                Fact.factStatus fact == Fact.Confirmed
                    && Fact.kind (Fact.revisionContent (Fact.currentRevision fact)) `elem` kinds
            Nothing -> False


validateAssetAccounts :: Journal.PostingContext -> AssetAccounts -> Validation [AssetError] ()
validateAssetAccounts context (AssetAccounts asset accumulated expense) =
    check
        ( Set.size (Set.fromList [asset, accumulated, expense]) == 3
            && typed asset Account.Asset Debit
            && typed accumulated Account.Asset Credit
            && typed expense Account.Expense Debit
        )
        InvalidAssetAccounts
    where
        chart = Journal.chart context
        typed i kind side = case Account.findAccount i chart of
            Just account ->
                Account.derivePostability i chart == Account.Postable
                    && Account.accountType account == kind
                    && Account.deriveNormalSide account == side
            Nothing -> False


validateRecognition
    :: AssetContext
    -> EconomicResource
    -> Decision.DecisionId
    -> AssetAccounts
    -> Money
    -> Validation [AssetError] ()
validateRecognition context resource recognition (AssetAccounts asset _ _) cost =
    case Decision.findDecision recognition (assetDecisions context) of
        Just decision
            | let
                input = Decision.decisionInput decision
            , Decision.decisionStatus decision == Decision.Confirmed
            , Decision.inputKind input == Decision.Recognition
            , Decision.inputTreatment input == Policy.CapitalizePPE
            , any (`elem` allowedSubjects) (Decision.inputSubjects input)
            , Decision.Postings lines' _ <- Decision.decisionOutcome decision ->
                let
                    recognized =
                        sum
                            [ minor (toMoney (Journal.liAmount l))
                            | l <- toList lines'
                            , Journal.liSide l == Debit
                            , Journal.liAccount l == asset
                            , maybe True (== resourceId resource) (Journal.liResource l)
                            ]
                in
                    check (minor cost > 0 && minor cost == recognized) RecognitionCostMismatch
        _ -> failure [InvalidRecognition recognition]
    where
        allowedSubjects = RefResource (resourceId resource) : map RefFact (acquisitionFacts (resourceInput resource))


validateOpen :: Journal.PostingContext -> Day -> Validation [AssetError] ()
validateOpen posting date = case Journal.findPeriodOf posting date of
    InPeriod _ Open -> ok ()
    _ -> failure [AssetPeriodNotOpen date]


makeEstimate
    :: AssetContext
    -> Money
    -> Decision.DecisionId
    -> Day
    -> EstimateInput
    -> Either [AssetError] EstimateVersion
makeEstimate context baseAmount i date inputs = case Policy.applicablePolicy date context.assetDecisionContext.decisionPolicies of
    Nothing -> Left [AssetPolicyUnavailable date]
    Just policy ->
        Right
            ( EstimateVersion
                baseAmount
                i
                date
                (Policy.versionRef policy)
                (Policy.policyRounding (Policy.versionContent policy))
                inputs
            )


recordEstimate
    :: AssetContext
    -> AssetState
    -> ResourceId
    -> EstimateVersion
    -> Maybe Decision.DecisionId
    -> Reason
    -> Either [AssetError] [AssetEffect]
recordEstimate context state i version old reason =
    assetDecide context state $ case old of
        Nothing -> Decision.RecordDecision version.estimateKey input Nothing
        Just previous -> Decision.SupersedeDecision previous version.estimateKey input reason Nothing
    where
        date = version.effectiveFrom
        EstimateInput life residual = version.estimateTerms
        input =
            ( systemDecision
                (RefResource i :| [])
                Decision.Estimate
                Policy.Depreciate
                (Decision.NoPosting Nothing)
                (Just reason)
                date
            )
                { Decision.inputBasisFacts = [("policy", displayPolicyRef version.policyRef)]
                , Decision.inputChange = EstimateChange <$ old
                , Decision.inputEstimates =
                    [ Decision.EstimateBasis "Useful life" (fromIntegral life) "months" ["Straight-line"] date
                    , Decision.EstimateBasis "Residual value" (fromInteger (minor residual)) "JPY" [] date
                    , Decision.EstimateBasis "Carrying value" (fromInteger version.carryingBase.minor) "JPY" [] date
                    ]
                }


systemDecision
    :: NonEmpty EntityRef
    -> Decision.DecisionKind
    -> Policy.Treatment
    -> Decision.Outcome
    -> Maybe Reason
    -> Day
    -> Decision.DecisionInput
systemDecision subjects kind treatment outcome reason date =
    Decision.DecisionInput
        subjects
        kind
        treatment
        outcome
        reason
        []
        []
        Nothing
        (System "owl-asset/v1")
        date
        date
        False
        Nothing
        []
        Nothing


assetDecide
    :: AssetContext -> AssetState -> Decision.DecisionCommand -> Either [AssetError] [AssetEffect]
assetDecide context state command =
    map AssetDecisionEffect
        <$> first (map AssetDecisionError) (Decision.decide input command (assetDecisions context))
    where
        base = assetDecisionContext context
        input =
            base
                { Decision.otherSubjectExists = \case
                    RefResource i -> isJust (findResource i state)
                    other -> Decision.otherSubjectExists base other
                }


applyEffect :: AssetContext -> AssetEffect -> AssetContext
applyEffect context = \case
    AssetChanged _ -> context
    AssetDecisionEffect (Decision.DecisionChanged event) -> context {assetDecisions = Decision.applyEvent (assetDecisions context) event}
    AssetDecisionEffect (Decision.DecisionJournal event) ->
        let
            decisionContext = assetDecisionContext context
        in
            context
                { assetDecisionContext =
                    decisionContext
                        { Decision.decisionLedger = Journal.applyEvent (Decision.decisionLedger decisionContext) event
                        }
                }


runDepreciation
    :: AssetContext
    -> AssetState
    -> PeriodId
    -> Day
    -> Map ResourceId (Decision.DecisionId, Journal.EntryId)
    -> Bool
    -> Either [AssetError] [AssetEffect]
runDepreciation context state period date ids post = do
    _ <-
        toEither
            ( validateOpen posting date
                *> check
                    (Journal.findPeriodOf posting date == InPeriod period Open)
                    (WrongDepreciationPeriod period date)
            )
    snd <$> foldM plan (context, []) due
    where
        posting = Decision.decisionPostingContext (assetDecisionContext context)
        due =
            [ (i, accounts, charge)
            | valuation <- assetValuations state
            , let
                i = valuation.valuedResource
            , let
                accounts = valuation.assetAccounts
            , Just resource <- [findResource i state]
            , Just charge <- [find ((== monthStart date) . chargeMonth) (schedule resource valuation)]
            , minor (chargeAmount charge) > 0
            ]
        plan current@(working, events) (i, AssetAccounts _ accumulated expense, charge)
            | any
                ((== Just key) . Journal.postingKey)
                (Journal.findDraftEntries ledger <> Journal.findActiveEntries ledger) =
                Right current
            | otherwise = do
                (decision, entry) <- maybe (Left [MissingDepreciationIds i]) Right (Map.lookup i ids)
                debit <- assetLine expense Debit i (minor (chargeAmount charge))
                credit <- assetLine accumulated Credit i (minor (chargeAmount charge))
                let
                    input =
                        ( systemDecision
                            (RefResource i :| [])
                            Decision.Measurement
                            Policy.Depreciate
                            (Decision.Postings (debit :| [credit]) Nothing)
                            Nothing
                            date
                        )
                            { Decision.inputCalculation = Just (chargeCalculation charge)
                            }
                extra <-
                    assetDecide
                        working
                        state
                        ( Decision.RecordDecision
                            decision
                            input
                            (Just (Decision.JournalTarget entry Journal.ClosingAdjustment "固定資産の減価償却" post (Just key) []))
                        )
                pure (foldl' applyEffect working extra, events <> extra)
            where
                ledger = Decision.decisionLedger (assetDecisionContext working)
                key = depreciationKey i period


depreciationKey :: ResourceId -> PeriodId -> Journal.PostingKey
depreciationKey (Id uuid) (PeriodId period) =
    Journal.PostingKey ("adj:dep:" <> UUID.toText uuid <> ":" <> period)


missingDepreciation
    :: (Day -> PeriodLookupResult) -> DateRange -> Journal.LedgerState -> AssetState -> [ResourceId]
missingDepreciation periodOf range ledger state =
    [ i
    | valuation <- assetValuations state
    , let
        i = valuation.valuedResource
    , Just resource <- [findResource i state]
    , let
        posted = Set.fromList (map Journal.postingKey (postedDepreciations i ledger))
    , any (unposted posted i) (schedule resource valuation)
    ]
    where
        unposted posted i charge =
            chargeMonth charge >= monthStart (rangeStart range)
                && chargeMonth charge <= rangeEnd range
                && minor (chargeAmount charge) > 0
                && case periodOf (chargeMonth charge) of
                    InPeriod period _ -> Set.notMember (Just (depreciationKey i period)) posted
                    NoFiscalYear -> True


postedDepreciations :: ResourceId -> Journal.LedgerState -> [Journal.JournalEntry]
postedDepreciations (Id uuid) ledger =
    [ entry
    | entry <- Journal.findActiveEntries ledger
    , Just (Journal.PostingKey key) <- [Journal.postingKey entry]
    , ("adj:dep:" <> UUID.toText uuid <> ":") `T.isPrefixOf` key
    ]


validateDepreciationThrough
    :: Journal.PostingContext
    -> Journal.LedgerState
    -> EconomicResource
    -> AssetValuation
    -> Day
    -> Validation [AssetError] ()
validateDepreciationThrough posting ledger resource valuation date =
    traverse_
        assertPosted
        [ chargeMonth charge
        | charge <- schedule resource valuation
        , chargeMonth charge <= monthStart date
        , minor (chargeAmount charge) > 0
        ]
    where
        i = resourceId resource
        posted = Set.fromList (map Journal.postingKey (postedDepreciations i ledger))
        assertPosted month = case Journal.findPeriodOf posting month of
            InPeriod period _ -> check (Set.member (Just (depreciationKey i period)) posted) (DepreciationNotPosted i period)
            NoFiscalYear -> failure [AssetPeriodNotOpen month]


assetBalances :: AssetValuation -> Journal.LedgerState -> Day -> (Integer, Integer)
assetBalances valuation ledger date =
    foldl'
        sumLine
        (0, 0)
        [ line
        | entry <- Journal.findPostedEntries ledger
        , Journal.accountingDate entry <= date
        , line <- Journal.journalLines entry
        , Journal.lineResource line == Just valuation.valuedResource
        ]
    where
        AssetAccounts asset accumulated _ = valuation.assetAccounts
        sumLine (cost, depreciation) line =
            let
                value = minor (toMoney (Journal.lineAmount line))
                signed = if Journal.lineSide line == Debit then value else negate value
            in
                ( cost + if Journal.lineAccount line == asset then signed else 0
                , depreciation - if Journal.lineAccount line == accumulated then signed else 0
                )


carryingAmount :: AssetValuation -> Journal.LedgerState -> Day -> Money
carryingAmount valuation ledger date =
    let
        (cost, accumulated) = assetBalances valuation ledger date
    in
        Money JPY (cost - accumulated)


assetLine :: AccountId -> Side -> ResourceId -> Integer -> Either [AssetError] Journal.LineInput
assetLine account side i amount = do
    positive <- first (const [InvalidAssetJournalAmount]) (mkPositive (Money JPY amount))
    pure (Journal.LineInput account Nothing side positive Nothing Nothing Nothing (Just i))


disposalLines
    :: ResourceId
    -> AssetAccounts
    -> DisposalAccounts
    -> Integer
    -> Integer
    -> Integer
    -> Either [AssetError] (NonEmpty Journal.LineInput)
disposalLines i (AssetAccounts asset accumulated _) (DisposalAccounts cash gain loss) proceeds cost depreciation = do
    remove <- assetLine asset Credit i cost
    let
        net = proceeds - (cost - depreciation)
    other <-
        traverse
            (\(account, side, value) -> assetLine account side i value)
            [ (account, side, amount)
            | (account, side, amount) <-
                [ (accumulated, Debit, depreciation)
                , (cash, Debit, proceeds)
                , (gain, Credit, net)
                , (loss, Debit, negate net)
                ]
            , amount > 0
            ]
    pure (remove :| other)


applyEvent :: AssetState -> AssetEvent -> AssetState
applyEvent (AssetState resources valuations) = \case
    ResourceRegistered resource -> AssetState (Map.insert (resourceId resource) resource resources) valuations
    ResourceMadeAvailable i date _ ->
        AssetState
            ( Map.adjust
                (\(EconomicResource key input) -> EconomicResource key (input {availableOn = Just date}))
                i
                resources
            )
            valuations
    AssetValuationEstablished valuation -> AssetState resources (Map.insert valuation.valuedResource valuation valuations)
    AssetEstimateRevised i version ->
        change i (\valuation -> valuation {estimates = version NE.<| valuation.estimates})
    AssetDisposed i result ->
        change i (\valuation -> valuation {disposal = Just result})
    where
        change i f = AssetState resources (Map.adjust f i valuations)
