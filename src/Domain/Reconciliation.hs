-- | 外部資料と元帳の照合（設計書 6.10）。
module Domain.Reconciliation
    ( ReconciliationId
    , StatementObservation (..)
    , StatementSource (..)
    , ManualBalance (..)
    , PairChoice (..)
    , PairBasis (..)
    , Pair
    , pairObservation
    , pairLine
    , pairBasis
    , TraceCandidate (..)
    , DifferenceKind (..)
    , Justification
    , justificationTarget
    , justificationKind
    , justificationReason
    , RecResult (..)
    , ReconciliationStatus (..)
    , Reconciliation
    , reconciliationId
    , reconciliationAccount
    , reconciliationCoverage
    , reconciliationStatus
    , reconciliationPairs
    , reconciliationSources
    , reconciliationJustifications
    , ReconciliationState
    , emptyReconciliations
    , findReconciliation
    , allReconciliations
    , proposeTracePairs
    , staleReconciliations
    , activeConfirmations
    , uncovered
    , ReconciliationContext (..)
    , ReconciliationCommand (..)
    , ReconciliationEvent (..)
    , ReconciliationError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day, addDays)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId, Side)
import Domain.Decision (DecisionId)
import Domain.Evidence (EvidenceId)
import Domain.Fact (FactId)
import Domain.Ingestion (ImportId, ObservationId)
import Domain.Ledger.Journal (LedgerState)
import Domain.Shared.Actor (Actor)
import Domain.Shared.DateRange (DateRange, containsDay, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Id
import Domain.Shared.Money (Currency (JPY), Money (..), toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation

import Domain.Ledger.Journal qualified as Journal


type ReconciliationId = Id 'KReconciliation


data StatementObservation = StatementObservation ObservationId Day Money (Maybe Money) (Maybe FactId)
    deriving stock (Data, Eq, Generic, Show)


data StatementSource = StatementSource AccountId (Maybe DateRange) [StatementObservation]
    deriving stock (Data, Eq, Generic, Show)


data ManualBalance = ManualBalance Day Money EvidenceId
    deriving stock (Data, Eq, Generic, Show)


data PairChoice = UseTrace | ManualPair Reason deriving stock (Data, Eq, Generic, Show)


data PairBasis = ViaTrace FactId DecisionId | ManuallyPaired Reason
    deriving stock (Data, Eq, Generic, Show)


data Pair = Pair ObservationId LineId PairBasis deriving stock (Data, Eq, Generic, Show)


data TraceCandidate = TraceCandidate ObservationId LineId FactId DecisionId
    deriving stock (Data, Eq, Generic, Show)


data DifferenceKind = TimingDifference | ExternalError | OtherDifference
    deriving stock (Data, Eq, Generic, Show)


data Justification = Justification (Either ObservationId LineId) DifferenceKind Reason
    deriving stock (Data, Eq, Generic, Show)


pairObservation :: Pair -> ObservationId
pairObservation (Pair observation _ _) = observation


pairLine :: Pair -> LineId
pairLine (Pair _ line _) = line


pairBasis :: Pair -> PairBasis
pairBasis (Pair _ _ basis) = basis


justificationTarget :: Justification -> Either ObservationId LineId
justificationTarget (Justification target _ _) = target


justificationKind :: Justification -> DifferenceKind
justificationKind (Justification _ kind _) = kind


justificationReason :: Justification -> Reason
justificationReason (Justification _ _ reason) = reason


data RecResult = RecResult {
    ledgerBalance :: Money
    , statementBalance :: Maybe Money
    , difference :: Maybe Money
    , unmatchedObservations :: [ObservationId]
    , unmatchedLines :: [LineId]
    , unexplained :: Maybe Money
    , coverageGaps :: [DateRange]
    }
    deriving stock (Data, Eq, Generic, Show)


data ReconciliationStatus
    = ReconciliationDraft
    | ReconciliationConfirmedStatus Actor RecResult
    | ReconciliationSupersededStatus ReconciliationId Actor RecResult
    deriving stock (Data, Eq, Generic, Show)


data Reconciliation = Reconciliation {
    recId :: ReconciliationId
    , recAccount :: AccountId
    , recSide :: Side
    , recSources :: [ImportId]
    , recCoverage :: DateRange
    , recManualBalance :: Maybe ManualBalance
    , recReplaces :: Maybe ReconciliationId
    , recPairs :: [Pair]
    , recJustifications :: [Justification]
    , recStatus :: ReconciliationStatus
    }
    deriving stock (Data, Eq, Generic, Show)


reconciliationId :: Reconciliation -> ReconciliationId
reconciliationId = recId


reconciliationAccount :: Reconciliation -> AccountId
reconciliationAccount = recAccount


reconciliationCoverage :: Reconciliation -> DateRange
reconciliationCoverage = recCoverage


reconciliationStatus :: Reconciliation -> ReconciliationStatus
reconciliationStatus = recStatus


reconciliationPairs :: Reconciliation -> [Pair]
reconciliationPairs = recPairs


-- | 照合の対象にした取込（説明系の読み取りモデルが由来として使う）。
reconciliationSources :: Reconciliation -> [ImportId]
reconciliationSources = recSources


reconciliationJustifications :: Reconciliation -> [Justification]
reconciliationJustifications = recJustifications


newtype ReconciliationState = ReconciliationState (Map ReconciliationId Reconciliation)
    deriving stock (Data, Eq, Generic, Show)


emptyReconciliations :: ReconciliationState
emptyReconciliations = ReconciliationState Map.empty


findReconciliation :: ReconciliationId -> ReconciliationState -> Maybe Reconciliation
findReconciliation i (ReconciliationState reconciliations) = Map.lookup i reconciliations


-- | 置き換えられた照合も含むすべての照合。
allReconciliations :: ReconciliationState -> [Reconciliation]
allReconciliations (ReconciliationState reconciliations) = Map.elems reconciliations


activeConfirmations :: ReconciliationState -> [Reconciliation]
activeConfirmations (ReconciliationState reconciliations) =
    [rec | rec <- Map.elems reconciliations, ReconciliationConfirmedStatus _ _ <- [recStatus rec]]


proposeTracePairs
    :: ReconciliationContext -> ReconciliationId -> ReconciliationState -> [TraceCandidate]
proposeTracePairs context i state = case findReconciliation i state of
    Just rec
        | recStatus rec == ReconciliationDraft -> uniquePairs rec
    _ -> []
    where
        uniquePairs rec =
            [candidate | (line, candidate) <- candidates, Map.lookup line occurrences == Just (1 :: Int)]
            where
                reserved = reservedPairs rec state
                takenObservations = Set.fromList (map pairObservation reserved)
                takenLines = Set.fromList (map pairLine reserved)
                matchesFor = traceCandidates context rec
                candidates =
                    [ (line, candidate)
                    | observation <- Map.keys (observationsFor context rec)
                    , Set.notMember observation takenObservations
                    , [candidate@(TraceCandidate _ line _ _)] <- [matchesFor observation]
                    , Set.notMember line takenLines
                    ]
                occurrences = Map.fromListWith (+) [(line, 1) | (line, _) <- candidates]


staleReconciliations :: LedgerState -> ReconciliationState -> [ReconciliationId]
staleReconciliations ledger (ReconciliationState reconciliations) =
    [ recId rec
    | rec <- Map.elems reconciliations
    , ReconciliationConfirmedStatus _ result <- [recStatus rec]
    , Map.keysSet (linesFor ledger rec)
        /= Set.fromList (map pairLine (recPairs rec) <> unmatchedLines result)
    ]


data ReconciliationContext = ReconciliationContext {
    reconciliationAccountSide :: AccountId -> Maybe Side
    , findStatementSource :: ImportId -> Maybe StatementSource
    , reconciliationLedger :: LedgerState
    , traceDecisions :: FactId -> Set DecisionId
    , statementEvidenceExists :: EvidenceId -> Bool
    }


data ReconciliationCommand
    = StartReconciliation
        ReconciliationId
        AccountId
        [ImportId]
        DateRange
        (Maybe ManualBalance)
        (Maybe ReconciliationId)
    | PairItems ReconciliationId ObservationId LineId PairChoice
    | UnpairItems ReconciliationId ObservationId Reason
    | JustifyDifference ReconciliationId (Either ObservationId LineId) DifferenceKind Reason
    | ConfirmReconciliation ReconciliationId Actor
    deriving stock (Data, Eq, Generic, Show)


data ReconciliationEvent
    = ReconciliationStarted Reconciliation
    | ItemsPaired ReconciliationId Pair
    | ItemsUnpaired ReconciliationId ObservationId Reason
    | DifferenceJustified ReconciliationId Justification
    | ReconciliationConfirmed ReconciliationId Actor RecResult
    deriving stock (Data, Eq, Generic, Show)


data ReconciliationError
    = DuplicateReconciliationId ReconciliationId
    | ReconciliationNotFound ReconciliationId
    | ReconciliationNotDraft ReconciliationId
    | InvalidReconciliationReplacement ReconciliationId
    | AccountNotReconcilable AccountId
    | SourceAccountMismatch ImportId
    | SourceNotFound ImportId
    | StatementBalanceOutsideCoverage Day
    | StatementEvidenceUnavailable EvidenceId
    | ObservationAlreadyPaired ObservationId
    | LineAlreadyPaired LineId
    | ObservationOutsideReconciliation ObservationId
    | LineOutsideReconciliation LineId
    | ObservationNotPaired ObservationId
    | TraceNotUnique ObservationId
    | DifferenceAlreadyJustified (Either ObservationId LineId)
    | DifferenceAlreadyPaired (Either ObservationId LineId)
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ReconciliationContext
    -> ReconciliationCommand
    -> ReconciliationState
    -> Either [ReconciliationError] [ReconciliationEvent]
decide context command state = fmap (: []) $ case command of
    StartReconciliation i account sources coverage balance replaces ->
        toEither (startReconciliation context state i account sources coverage balance replaces)
    PairItems i obs line choice -> withDraft i $ \rec -> do
        _ <-
            toEither (validatePair context rec obs line *> validateFreePair (reservedPairs rec state) obs line)
        basis <- case choice of
            ManualPair reason -> Right (ManuallyPaired reason)
            UseTrace -> case traceCandidates context rec obs of
                [TraceCandidate _ candidate fact decision] | candidate == line -> Right (ViaTrace fact decision)
                _ -> Left [TraceNotUnique obs]
        pure (ItemsPaired i (Pair obs line basis))
    UnpairItems i obs reason -> withDraft i $ \rec ->
        toEither
            ( ItemsUnpaired i obs reason
                <$ check (any ((== obs) . pairObservation) (recPairs rec)) (ObservationNotPaired obs)
            )
    JustifyDifference i target kind reason -> withDraft i $ \rec ->
        toEither
            ( DifferenceJustified i (Justification target kind reason)
                <$ ( validateDifference rec target
                        *> check (not (any (pairHas target) (recPairs rec))) (DifferenceAlreadyPaired target)
                        *> check
                            (not (any ((== target) . justificationTarget) (recJustifications rec)))
                            (DifferenceAlreadyJustified target)
                   )
            )
    ConfirmReconciliation i actor -> withDraft i $ \rec ->
        toEither
            ( ReconciliationConfirmed i actor (calculateResult context rec)
                <$ ( validateReplacement state (recAccount rec) (recCoverage rec) (recReplaces rec)
                        *> traverse_ (\pair -> validatePair context rec (pairObservation pair) (pairLine pair)) (recPairs rec)
                   )
            )
    where
        withDraft i f = case findReconciliation i state of
            Nothing -> Left [ReconciliationNotFound i]
            Just rec | recStatus rec == ReconciliationDraft -> f rec
            Just _ -> Left [ReconciliationNotDraft i]
        validateDifference rec =
            either
                (\obs -> check (Map.member obs (observationsFor context rec)) (ObservationOutsideReconciliation obs))
                ( \line ->
                    check
                        (Map.member line (linesFor (reconciliationLedger context) rec))
                        (LineOutsideReconciliation line)
                )


startReconciliation
    :: ReconciliationContext
    -> ReconciliationState
    -> ReconciliationId
    -> AccountId
    -> [ImportId]
    -> DateRange
    -> Maybe ManualBalance
    -> Maybe ReconciliationId
    -> Validation [ReconciliationError] ReconciliationEvent
startReconciliation context state i account sources coverage balance replaces =
    ( \side ->
        ReconciliationStarted
            (Reconciliation i account side uniqueSources coverage balance replaces [] [] ReconciliationDraft)
    )
        <$> ( maybe (failure [AccountNotReconcilable account]) ok (reconciliationAccountSide context account)
                <* check (not (isJust (findReconciliation i state))) (DuplicateReconciliationId i)
                <* traverse_ validateSource uniqueSources
                <* maybe (ok ()) validateBalance balance
                <* validateReplacement state account coverage replaces
            )
    where
        uniqueSources = Set.toList (Set.fromList sources)
        validateSource source = case findStatementSource context source of
            Nothing -> failure [SourceNotFound source]
            Just (StatementSource actual _ _) -> check (actual == account) (SourceAccountMismatch source)
        validateBalance (ManualBalance date _ evidence) =
            check (containsDay coverage date) (StatementBalanceOutsideCoverage date)
                *> check (statementEvidenceExists context evidence) (StatementEvidenceUnavailable evidence)


validateReplacement
    :: ReconciliationState
    -> AccountId
    -> DateRange
    -> Maybe ReconciliationId
    -> Validation [ReconciliationError] ()
validateReplacement state account coverage = maybe (ok ()) $ \old ->
    check
        ( case findReconciliation old state of
            Just rec
                | ReconciliationConfirmedStatus _ _ <- recStatus rec ->
                    recAccount rec == account && recCoverage rec == coverage
            _ -> False
        )
        (InvalidReconciliationReplacement old)


observationsFor :: ReconciliationContext -> Reconciliation -> Map ObservationId StatementObservation
observationsFor context rec =
    Map.fromList
        [ (i, row)
        | source <- recSources rec
        , Just (StatementSource _ _ observations) <- [findStatementSource context source]
        , row@(StatementObservation i date _ _ _) <- observations
        , containsDay (recCoverage rec) date
        ]


linesFor :: LedgerState -> Reconciliation -> Map LineId (Journal.JournalEntry, Journal.JournalLine)
linesFor ledger rec =
    Map.fromList
        [ (LineId (Journal.entryId entry) (Journal.lineNo line), (entry, line))
        | entry <- Journal.findActiveEntries ledger
        , containsDay (recCoverage rec) (Journal.accountingDate entry)
        , line <- Journal.journalLines entry
        , Journal.lineAccount line == recAccount rec
        ]


validatePair
    :: ReconciliationContext
    -> Reconciliation
    -> ObservationId
    -> LineId
    -> Validation [ReconciliationError] ()
validatePair context rec obs line =
    check (Map.member obs (observationsFor context rec)) (ObservationOutsideReconciliation obs)
        *> check
            (Map.member line (linesFor (reconciliationLedger context) rec))
            (LineOutsideReconciliation line)


reservedPairs :: Reconciliation -> ReconciliationState -> [Pair]
reservedPairs rec (ReconciliationState reconciliations) =
    [ pair
    | other <- Map.elems reconciliations
    , Just (recId other) /= recReplaces rec
    , case recStatus other of ReconciliationSupersededStatus {} -> False; _ -> True
    , pair <- recPairs other
    ]


validateFreePair :: [Pair] -> ObservationId -> LineId -> Validation [ReconciliationError] ()
validateFreePair pairs obs line =
    check (not (any ((== obs) . pairObservation) pairs)) (ObservationAlreadyPaired obs)
        *> check (not (any ((== line) . pairLine) pairs)) (LineAlreadyPaired line)


pairHas :: Either ObservationId LineId -> Pair -> Bool
pairHas target pair = either (== pairObservation pair) (== pairLine pair) target


traceCandidates :: ReconciliationContext -> Reconciliation -> ObservationId -> [TraceCandidate]
traceCandidates context rec = \obs ->
    [ TraceCandidate obs lineId fact decision
    | Just (StatementObservation _ _ amount _ (Just fact)) <-
        [Map.lookup obs observations]
    , (lineId, (entry, line)) <- linesInPeriod
    , signedLine rec line == amount
    , Journal.FromDecisions provenance <- [Journal.origin entry]
    , decision <- toList provenance
    , Set.member decision (traceDecisions context fact)
    ]
    where
        observations = observationsFor context rec
        linesInPeriod = Map.toList (linesFor (reconciliationLedger context) rec)


signedLine :: Reconciliation -> Journal.JournalLine -> Money
signedLine rec line
    | Journal.lineSide line == recSide rec = value
    | otherwise = value {minor = negate (minor value)}
    where
        value = toMoney (Journal.lineAmount line)


calculateResult :: ReconciliationContext -> Reconciliation -> RecResult
calculateResult context rec =
    RecResult
        balance
        statement
        delta
        unpairedObs
        unpairedLines
        (fmap (\value -> value {minor = minor value - explained}) delta)
        gaps
    where
        known = observationsFor context rec
        linesInPeriod = linesFor (reconciliationLedger context) rec
        openObservations = Map.withoutKeys known (Set.fromList (map pairObservation (recPairs rec)))
        openLines = Map.withoutKeys linesInPeriod (Set.fromList (map pairLine (recPairs rec)))
        unpairedObs = Map.keys openObservations
        unpairedLines = Map.keys openLines
        autoBalance = case Set.toList
            ( Set.fromList
                [ value
                | StatementObservation _ date _ (Just value) _ <- Map.elems known
                , date == rangeEnd (recCoverage rec)
                ]
            ) of
            [n] -> Just n
            _ -> Nothing
        (asOf, statement) = case recManualBalance rec of
            Just (ManualBalance date value _) -> (date, Just value)
            Nothing -> (rangeEnd (recCoverage rec), autoBalance)
        balance =
            Money
                JPY
                ( sum
                    [ minor (signedLine rec line)
                    | entry <- Journal.findPostedEntries (reconciliationLedger context)
                    , Journal.accountingDate entry <= asOf
                    , line <- Journal.journalLines entry
                    , Journal.lineAccount line == recAccount rec
                    ]
                )
        delta = (\external -> external {minor = minor external - minor balance}) <$> statement
        explained = sum (mapMaybe justificationEffect (recJustifications rec))
        justificationEffect justification = case justificationTarget justification of
            Left i
                | Just (StatementObservation _ date amount _ _) <- Map.lookup i openObservations
                , date <= asOf ->
                    Just (minor amount)
            Right i
                | Just (entry, line) <- Map.lookup i openLines
                , Journal.accountingDate entry <= asOf ->
                    Just (negate (minor (signedLine rec line)))
            _ -> Nothing
        gaps =
            uncovered
                (recCoverage rec)
                [ range
                | i <- recSources rec
                , Just (StatementSource _ (Just range) _) <- [findStatementSource context i]
                ]


uncovered :: DateRange -> [DateRange] -> [DateRange]
uncovered coverage sources = go (rangeStart coverage) (sort sources)
    where
        end = rangeEnd coverage
        go start _ | start > end = []
        go start [] = maybe [] pure (mkDateRange start end)
        go start (source : rest)
            | rangeEnd source < start = go start rest
            | otherwise =
                maybe [] pure (mkDateRange start (min end (addDays (-1) (rangeStart source))))
                    <> go (addDays 1 (rangeEnd source)) rest


applyEvent :: ReconciliationState -> ReconciliationEvent -> ReconciliationState
applyEvent (ReconciliationState reconciliations) event = ReconciliationState $ case event of
    ReconciliationStarted rec -> Map.insert (recId rec) rec reconciliations
    ItemsPaired i pair -> change i (\rec -> rec {recPairs = recPairs rec <> [pair]})
    ItemsUnpaired i obs _ -> change i (\rec -> rec {recPairs = filter ((/= obs) . pairObservation) (recPairs rec)})
    DifferenceJustified i justification -> change i (\rec -> rec {recJustifications = recJustifications rec <> [justification]})
    ReconciliationConfirmed i actor result ->
        let
            finalized = change i (\rec -> rec {recStatus = ReconciliationConfirmedStatus actor result})
        in
            case Map.lookup i reconciliations >>= recReplaces of
                Nothing -> finalized
                Just old -> Map.adjust (supersede i) old finalized
    where
        change i f = Map.adjust f i reconciliations
        supersede i rec = case recStatus rec of
            ReconciliationConfirmedStatus actor result -> rec {recStatus = ReconciliationSupersededStatus i actor result}
            _ -> rec
