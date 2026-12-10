{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 外部明細の取込と観測情報の同一性判定（設計書 6.4）。
module Owl.Domain.Ingestion
    ( ImportId
    , ObservationId
    , Encoding (..)
    , Column (..)
    , DateFormat (..)
    , AmountColumns (..)
    , NegativeFormat (..)
    , AmountFormat (..)
    , ProfileInput (..)
    , ProfileRef (..)
    , NormalizedRow (..)
    , RawRow (..)
    , RowIssue (..)
    , RowError (..)
    , normalizeRow
    , DuplicateBasis (..)
    , Resolution (..)
    , Observation
    , observationId
    , observationBatch
    , observationRaw
    , observationRow
    , observationNormalized
    , observationFingerprint
    , observationResolution
    , observationDuplicateCandidate
    , Coverage (..)
    , ImportResult (..)
    , ImportBatch
    , importId
    , batchSource
    , batchProfile
    , batchAccount
    , batchCoverage
    , batchResult
    , IngestionState
    , emptyIngestion
    , findImport
    , allImports
    , allProfiles
    , findObservation
    , allObservations
    , findBatchObservations
    , findProfile
    , MatchCandidate (..)
    , MatchReason (..)
    , matchCandidates
    , IngestionContext (..)
    , IngestionCommand (..)
    , IngestionEvent (..)
    , IngestionEffect (..)
    , IngestionError (..)
    , decide
    , applyEvent
    )
where

import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Either (partitionEithers)
import Data.Foldable (find, traverse_)
import Data.List (mapAccumL, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, diffDays)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import GHC.Generics (Generic)
import Text.Read (readMaybe)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Book.Account (AccountId)
import Owl.Domain.Counterparty (CounterpartyId, emptyCounterparties)
import Owl.Domain.Fact (FactId)
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.DateRange (DateRange, mkDateRange)
import Owl.Domain.Shared.Digest (ContentHash, ObservationFingerprint, frameFields, sha256Text)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Currency (JPY), Money (..))
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Owl.Domain.Shared.Validation

import Owl.Domain.Evidence qualified as Evidence
import Owl.Domain.Fact qualified as Fact


type ImportId = Id 'KImport


type ObservationId = Id 'KObservation


data Encoding = Utf8 | Cp932 deriving stock (Data, Eq, Generic, Show)


data Column = Named Text | Numbered Int deriving stock (Data, Eq, Generic, Show)


data DateFormat = YmdSlash | YmdHyphen deriving stock (Data, Eq, Generic, Show)


data AmountColumns = Signed Column | InOut Column Column deriving stock (Data, Eq, Generic, Show)


data NegativeFormat = Minus | Triangle | Parentheses deriving stock (Data, Eq, Generic, Show)


data AmountFormat = AmountFormat Bool NegativeFormat deriving stock (Data, Eq, Generic, Show)


data ProfileInput = ProfileInput
    { profileEncoding :: Encoding
    , profileDelimiter :: Char
    , profileHeaderRows :: Int
    , profileDate :: (Column, DateFormat)
    , profileAmount :: AmountColumns
    , profileAmountFormat :: AmountFormat
    , profileDescription :: [Column]
    , profileCounterparty :: Maybe Column
    , profileReference :: Maybe Column
    , profileBalance :: Maybe Column
    }
    deriving stock (Data, Eq, Generic, Show)


data ProfileRef = ProfileRef Text Integer deriving stock (Data, Eq, Generic, Ord, Show)


data NormalizedRow = NormalizedRow
    { rowDate :: Day
    , rowAmount :: Money
    , rowDescription :: Text
    , rowCounterparty :: Maybe Text
    , rowReference :: Maybe Text
    , rowBalance :: Maybe Money
    }
    deriving stock (Data, Eq, Generic, Show)


data RawRow = RawRow [Text] | UnreadableRow [Text] Text deriving stock (Data, Eq, Generic, Show)


data RowIssue
    = MissingColumn Column
    | AmbiguousColumn Column
    | InvalidDate Text
    | InvalidAmount Text
    | InvalidInOut
    | MalformedRow Text
    deriving stock (Data, Eq, Generic, Show)


data RowError = RowError Int [Text] [RowIssue] deriving stock (Data, Eq, Generic, Show)


normalizeRow :: ProfileInput -> [Text] -> Int -> [Text] -> Either RowError NormalizedRow
normalizeRow profile headers n raw =
    first (RowError n raw) . toEither $
        NormalizedRow
            <$> fromColumn (fst (profileDate profile)) parseDate
            <*> amount
            <*> (T.unwords . filter (not . T.null) <$> traverse cell (profileDescription profile))
            <*> optionalText (profileCounterparty profile)
            <*> optionalText (profileReference profile)
            <*> optional (profileBalance profile) parseMoney
    where
        cell col = case col of
            Numbered index -> at col index
            Named name -> case [index | (index, header) <- zip [1 ..] headers, header == name] of
                [index] -> at col index
                [] -> failure [MissingColumn col]
                _ -> failure [AmbiguousColumn col]
        at col index
            | index <= 0 = failure [MissingColumn col]
            | otherwise = case drop (index - 1) raw of
                value : _ -> ok (T.strip value)
                _ -> failure [MissingColumn col]
        fromColumn :: Column -> (Text -> Validation [RowIssue] a) -> Validation [RowIssue] a
        fromColumn col parse = case toEither (cell col) of
            Left issues -> failure issues
            Right value -> parse value
        optional :: Maybe Column -> (Text -> Validation [RowIssue] a) -> Validation [RowIssue] (Maybe a)
        optional col parse = case col of
            Nothing -> ok Nothing
            Just column -> fromColumn column (\value -> if T.null value then ok Nothing else Just <$> parse value)
        optionalText col = optional col ok
        format = case snd (profileDate profile) of YmdSlash -> "%Y/%m/%d"; YmdHyphen -> "%Y-%m-%d"
        parseDate value =
            maybe (failure [InvalidDate value]) ok (parseTimeM True defaultTimeLocale format (T.unpack value))
        parseMoney value =
            maybe
                (failure [InvalidAmount value])
                (ok . Money JPY)
                (parseAmount (profileAmountFormat profile) value)
        amount = case profileAmount profile of
            Signed col -> fromColumn col parseMoney
            InOut credit debit ->
                case toEither ((,) <$> amountOrZero credit <*> amountOrZero debit) of
                    Left issues -> failure issues
                    Right (incoming, outgoing) ->
                        Money JPY (incoming - outgoing)
                            <$ check (incoming >= 0 && outgoing >= 0 && (incoming == 0 || outgoing == 0)) InvalidInOut
        amountOrZero col = fromColumn col (\value -> if T.null value then ok 0 else minor <$> parseMoney value)


parseAmount :: AmountFormat -> Text -> Maybe Integer
parseAmount (AmountFormat grouped format) raw
    | validGroups = (sign *) <$> readMaybe @Integer (T.unpack (T.concat groups))
    | otherwise = Nothing
    where
        (sign, digits) = case format of
            Minus | Just number <- T.stripPrefix "-" raw -> (-1, number)
            Triangle | Just number <- T.stripPrefix "△" raw -> (-1, number)
            Parentheses | Just number <- T.stripPrefix "(" raw >>= T.stripSuffix ")" -> (-1, number)
            _ -> (1, raw)
        groups = T.splitOn "," digits
        validDigits text = not (T.null text) && T.all (\c -> '0' <= c && c <= '9') text
        validGroups = case groups of
            [part] -> validDigits part
            firstGroup : rest ->
                grouped
                    && validDigits firstGroup
                    && T.length firstGroup <= 3
                    && all (\part -> T.length part == 3 && validDigits part) rest
            [] -> False


data DuplicateBasis = FingerprintMatch | UserConfirmedDuplicate Reason
    deriving stock (Data, Eq, Generic, Show)


data Resolution
    = Unresolved
    | Duplicate ObservationId DuplicateBasis
    | Identified FactId Actor Reason
    | Ignored Reason
    deriving stock (Data, Eq, Generic, Show)


data Observation = Observation
    { observedId :: ObservationId
    , sourceBatch :: ImportId
    , sourceRow :: Int
    , rawCells :: [Text]
    , normalizedRow :: NormalizedRow
    , rowFingerprint :: ObservationFingerprint
    , resolution :: Resolution
    , duplicateCandidate :: Maybe ObservationId
    , rejectedFacts :: Set FactId
    }
    deriving stock (Data, Eq, Generic, Show)


observationId :: Observation -> ObservationId
observationId = (.observedId)


observationBatch :: Observation -> ImportId
observationBatch = (.sourceBatch)


observationRow :: Observation -> Int
observationRow = (.sourceRow)


observationRaw :: Observation -> [Text]
observationRaw = (.rawCells)


observationNormalized :: Observation -> NormalizedRow
observationNormalized = (.normalizedRow)


observationFingerprint :: Observation -> ObservationFingerprint
observationFingerprint = (.rowFingerprint)


observationResolution :: Observation -> Resolution
observationResolution = (.resolution)


observationDuplicateCandidate :: Observation -> Maybe ObservationId
observationDuplicateCandidate = (.duplicateCandidate)


data Coverage = DeclaredCoverage DateRange | InferredCoverage DateRange
    deriving stock (Data, Eq, Generic, Show)


data ImportResult = ImportResult Int Int Int Int Int [RowError]
    deriving stock (Data, Eq, Generic, Show)


data ImportBatch
    = ImportBatch
        ImportId
        Evidence.EvidenceId
        ContentHash
        ProfileRef
        ProfileInput
        AccountId
        (Maybe Coverage)
        ImportResult
    deriving stock (Data, Eq, Generic, Show)


importId :: ImportBatch -> ImportId
importId (ImportBatch i _ _ _ _ _ _ _) = i


batchSource :: ImportBatch -> Evidence.EvidenceId
batchSource (ImportBatch _ e _ _ _ _ _ _) = e


batchProfile :: ImportBatch -> ProfileRef
batchProfile (ImportBatch _ _ _ ref _ _ _ _) = ref


batchAccount :: ImportBatch -> AccountId
batchAccount (ImportBatch _ _ _ _ _ account _ _) = account


batchCoverage :: ImportBatch -> Maybe Coverage
batchCoverage (ImportBatch _ _ _ _ _ _ coverage _) = coverage


batchResult :: ImportBatch -> ImportResult
batchResult (ImportBatch _ _ _ _ _ _ _ result) = result


data IngestionState
    = IngestionState
        (Map ProfileRef ProfileInput)
        (Map ImportId ImportBatch)
        (Map ObservationId Observation)
    deriving stock (Data, Eq, Generic, Show)


emptyIngestion :: IngestionState
emptyIngestion = IngestionState Map.empty Map.empty Map.empty


findImport :: ImportId -> IngestionState -> Maybe ImportBatch
findImport i (IngestionState _ batches _) = Map.lookup i batches


allImports :: IngestionState -> [ImportBatch]
allImports (IngestionState _ batches _) = Map.elems batches


-- | 定義済みの取込プロファイルの全版（名前と版の昇順）。
allProfiles :: IngestionState -> [ProfileRef]
allProfiles (IngestionState profiles _ _) = Map.keys profiles


findObservation :: ObservationId -> IngestionState -> Maybe Observation
findObservation i (IngestionState _ _ observations) = Map.lookup i observations


allObservations :: IngestionState -> [Observation]
allObservations (IngestionState _ _ observations) = Map.elems observations


findBatchObservations :: ImportId -> IngestionState -> [Observation]
findBatchObservations i (IngestionState _ _ observations) =
    filter ((== i) . observationBatch) (Map.elems observations)


findProfile :: ProfileRef -> IngestionState -> Maybe ProfileInput
findProfile ref (IngestionState profiles _ _) = Map.lookup ref profiles


data MatchReason
    = AmountEqual
    | DateWithin Integer
    | ReferenceEqual Text
    | CounterpartySimilar [Text]
    | DescriptionSimilar [Text]
    deriving stock (Data, Eq, Generic, Show)


data MatchCandidate = MatchCandidate EntityRef [MatchReason]
    deriving stock (Data, Eq, Generic, Show)


-- | 観測の照合候補。事実の取引先は、引数で渡す名称（取引先マスタの現在の名称）で明細の取引先と比べる。
matchCandidates
    :: (CounterpartyId -> Maybe Text)
    -> ObservationId
    -> [(FactId, Fact.FactContent)]
    -> IngestionState
    -> [MatchCandidate]
matchCandidates counterpartyName i facts state@(IngestionState _ batches observations)
    | Just observation <- findObservation i state
    , observation.resolution == Unresolved =
        sortOn rank $
            [ MatchCandidate (RefFact fact) reasons
            | (fact, content) <- facts
            , Set.notMember fact observation.rejectedFacts
            , let
                reasons = matchFacts observation.normalizedRow content
            , worthConsidering reasons
            ]
                <> [ MatchCandidate (RefObservation (observationId other)) reasons
                   | other <- Map.elems observations
                   , other.sourceBatch /= observation.sourceBatch
                   , other.resolution == Unresolved
                   , fmap batchAccount (Map.lookup other.sourceBatch batches)
                        == fmap batchAccount (Map.lookup observation.sourceBatch batches)
                   , let
                        reasons = matchRows observation.normalizedRow other.normalizedRow
                   , worthConsidering reasons
                   ]
    | otherwise = []
    where
        rank (MatchCandidate target reasons) = (Down (sum (map score reasons)), target)
        score :: MatchReason -> Int
        score = \case
            (AmountEqual; ReferenceEqual _) -> 5
            DateWithin _ -> 3
            CounterpartySimilar _ -> 2
            DescriptionSimilar _ -> 1
        worthConsidering reasons = AmountEqual `elem` reasons && length reasons > 1 || any isReference reasons
        isReference (ReferenceEqual _) = True
        isReference _ = False
        matchFacts row fact =
            [ AmountEqual
            | currency (rowAmount row) == currency (Fact.amount fact)
            , abs (minor (rowAmount row)) == abs (minor (Fact.amount fact))
            ]
                <> dateReason (rowDate row) (Fact.occurredOn (Fact.dates fact))
                <> [ReferenceEqual ref | Just ref <- [rowReference row], Fact.contract fact == Just ref]
                <> commonText CounterpartySimilar (rowCounterparty row) (Fact.counterparty fact >>= counterpartyName)
                <> commonText DescriptionSimilar (Just (rowDescription row)) (Just (Fact.description fact))
        matchRows a b =
            [AmountEqual | rowAmount a == rowAmount b]
                <> dateReason (rowDate a) (rowDate b)
                <> [ReferenceEqual ref | Just ref <- [rowReference a], rowReference b == Just ref]
                <> commonText CounterpartySimilar (rowCounterparty a) (rowCounterparty b)
                <> commonText DescriptionSimilar (Just (rowDescription a)) (Just (rowDescription b))
        dateReason a b = let days = abs (diffDays a b) in [DateWithin days | days <= 3]
        commonText build a b =
            let
                shared = Set.toAscList (Set.intersection (terms a) (terms b))
            in
                [build shared | not (null shared)]
        terms = maybe Set.empty (Set.fromList . T.words . T.toCaseFold)


data IngestionContext = IngestionContext
    { importEvidence :: Evidence.EvidenceState
    , importAccountExists :: AccountId -> Bool
    , importFactAvailable :: FactId -> Bool
    }


data IngestionCommand
    = DefineImportProfile Text ProfileInput
    | ImportStatement
        ImportId
        Evidence.EvidenceId
        Evidence.EvidenceInput
        ProfileRef
        AccountId
        (Maybe DateRange)
        [Text]
        [(ObservationId, RawRow)]
    | IdentifyObservation ObservationId FactId Actor Reason
    | RejectCandidate ObservationId FactId Reason
    | MarkDuplicate ObservationId ObservationId Reason
    | IgnoreObservation ObservationId Reason
    | UnresolveObservation ObservationId Reason
    deriving stock (Data, Eq, Generic, Show)


data IngestionEvent
    = ImportProfileDefined ProfileRef ProfileInput
    | StatementImported ImportBatch [Observation]
    | ObservationIdentified ObservationId FactId Actor Reason
    | MatchCandidateRejected ObservationId FactId Reason
    | ObservationMarkedDuplicate ObservationId ObservationId Reason
    | ObservationIgnored ObservationId Reason
    | ObservationUnresolved ObservationId Reason
    deriving stock (Data, Eq, Generic, Show)


data IngestionEffect = IngestionChanged IngestionEvent | IngestionEvidence Evidence.EvidenceEvent
    deriving stock (Data, Eq, Generic, Show)


data IngestionError
    = EmptyProfileName
    | InvalidProfileHeaderCount
    | InvalidProfileDelimiter
    | ImportProfileNotFound ProfileRef
    | ImportAccountNotFound AccountId
    | AlreadyImported ImportId
    | DuplicateImportId ImportId
    | DuplicateObservationId ObservationId
    | ImportEvidenceError Evidence.EvidenceError
    | ObservationNotFound ObservationId
    | ObservationAlreadyResolved ObservationId
    | ObservationAlreadyUnresolved ObservationId
    | ImportFactUnavailable FactId
    | DuplicateSelfReference ObservationId
    | DuplicateObservationTarget ObservationId
    | CandidateAlreadyRejected FactId
    deriving stock (Data, Eq, Generic, Show)


decide
    :: IngestionContext -> IngestionCommand -> IngestionState -> Either [IngestionError] [IngestionEffect]
decide context command state@(IngestionState profiles _ _) = case command of
    DefineImportProfile raw contents ->
        changed (ImportProfileDefined ref contents)
            <$ toEither
                ( check (not (T.null name)) EmptyProfileName
                    *> check (profileHeaderRows contents >= 0) InvalidProfileHeaderCount
                    *> check (profileDelimiter contents `notElem` ['\r', '\n', '"', '\NUL']) InvalidProfileDelimiter
                )
        where
            name = T.strip raw
            ref = ProfileRef name (1 + maximum (0 : [n | ProfileRef other n <- Map.keys profiles, other == name]))
    ImportStatement i evidence input profile account coverage headers rows ->
        importStatement context state i evidence input profile account coverage headers rows
    IdentifyObservation i fact actor reason -> do
        _ <- requireUnresolved i
        _ <- toEither (check (importFactAvailable context fact) (ImportFactUnavailable fact))
        pure (changed (ObservationIdentified i fact actor reason))
    RejectCandidate i fact reason -> do
        observation <- requireUnresolved i
        _ <-
            toEither
                ( check (importFactAvailable context fact) (ImportFactUnavailable fact)
                    *> check (Set.notMember fact observation.rejectedFacts) (CandidateAlreadyRejected fact)
                )
        pure (changed (MatchCandidateRejected i fact reason))
    MarkDuplicate i original reason -> do
        _ <- requireUnresolved i
        target <- requireObservation original
        _ <-
            toEither
                ( check (i /= original) (DuplicateSelfReference i)
                    *> check (isOriginal target) (DuplicateObservationTarget original)
                )
        pure (changed (ObservationMarkedDuplicate i original reason))
    IgnoreObservation i reason -> changed (ObservationIgnored i reason) <$ requireUnresolved i
    UnresolveObservation i reason -> do
        observation <- requireObservation i
        changed (ObservationUnresolved i reason)
            <$ toEither (check (observationResolution observation /= Unresolved) (ObservationAlreadyUnresolved i))
    where
        changed = (: []) . IngestionChanged
        requireObservation i = maybe (Left [ObservationNotFound i]) Right (findObservation i state)
        requireUnresolved i = do
            observation <- requireObservation i
            observation
                <$ toEither (check (observationResolution observation == Unresolved) (ObservationAlreadyResolved i))


isOriginal :: Observation -> Bool
isOriginal observation = case observationResolution observation of
    Duplicate _ _ -> False
    _ -> True


importStatement
    :: IngestionContext
    -> IngestionState
    -> ImportId
    -> Evidence.EvidenceId
    -> Evidence.EvidenceInput
    -> ProfileRef
    -> AccountId
    -> Maybe DateRange
    -> [Text]
    -> [(ObservationId, RawRow)]
    -> Either [IngestionError] [IngestionEffect]
importStatement context state@(IngestionState _ batches observations) i proposedEvidence input ref account declared headers rows = do
    profile <-
        toEither $
            maybe (failure [ImportProfileNotFound ref]) ok (findProfile ref state)
                <* check (importAccountExists context account) (ImportAccountNotFound account)
                <* maybe (ok ()) (failure . (: []) . AlreadyImported . importId) sameBatch
                <* check (Map.notMember i batches) (DuplicateImportId i)
                <* traverse_ (\obs -> check (not (isUsed obs)) (DuplicateObservationId obs)) (Map.keys rowIds)
    (evidence, events) <- case Evidence.findEvidenceByHash hash (importEvidence context) of
        Just existing
            | Evidence.evidenceStatus existing == Evidence.Current -> Right (Evidence.evidenceId existing, [])
            | otherwise -> Left [ImportEvidenceError (Evidence.NotCurrent (Evidence.evidenceId existing))]
        Nothing -> do
            registered <-
                first (map ImportEvidenceError) $
                    Evidence.decide
                        (Evidence.EvidenceContext (const False) (\_ _ -> Nothing) emptyCounterparties)
                        (Evidence.AcquireEvidence proposedEvidence input)
                        (importEvidence context)
            pure (proposedEvidence, map IngestionEvidence registered)
    let
        (errors, normalized) = partitionEithers (zipWith (normalize profile) [profileHeaderRows profile + 1 ..] rows)
    let
        imported = snd (mapAccumL createObservation Map.empty normalized)
    let
        coverage = (DeclaredCoverage <$> declared) <|> inferredCoverage imported
    let
        duplicates = length (filter (not . isOriginal) imported)
    let
        needsReview =
            length
                [ ()
                | observation <- imported
                , observationResolution observation == Unresolved
                , isJust (observationDuplicateCandidate observation)
                ]
    let
        counts =
            ImportResult
                (length rows)
                (length imported - duplicates - needsReview)
                duplicates
                needsReview
                (length errors)
                errors
    let
        batch = ImportBatch i evidence hash ref profile account coverage counts
    pure (events <> [IngestionChanged (StatementImported batch imported)])
    where
        hash = Evidence.eiHash input
        sameBatch =
            find (\(ImportBatch _ _ sourceHash profile _ _ _ _) -> hash == sourceHash && ref == profile) batches
        rowIds = Map.fromListWith (+) [(obs, 1 :: Int) | (obs, _) <- rows]
        isUsed obs = Map.member obs observations || Map.findWithDefault 0 obs rowIds > 1
        normalize profile rowNo (obs, raw) = case raw of
            UnreadableRow cells reason -> Left (RowError rowNo cells [MalformedRow reason])
            RawRow cells -> (obs,rowNo,cells,) <$> normalizeRow profile headers rowNo cells
        originalKeys =
            Map.fromListWith
                min
                [ (observation.rowFingerprint, observation.observedId)
                | observation <- Map.elems observations
                , isOriginal observation
                ]
        createObservation occurrences (obs, rowNo, raw, normalized) =
            ( Map.insert fields (occurrence + 1) occurrences
            , Observation
                { observedId = obs
                , sourceBatch = i
                , sourceRow = rowNo
                , rawCells = raw
                , normalizedRow = normalized
                , rowFingerprint = key
                , resolution = initialResolution
                , duplicateCandidate = candidate
                , rejectedFacts = Set.empty
                }
            )
            where
                fields =
                    ( rowDate normalized
                    , rowAmount normalized
                    , T.toCaseFold (rowDescription normalized)
                    , rowBalance normalized
                    )
                occurrence = Map.findWithDefault 0 fields occurrences
                key = case fields of
                    (date, amount, description, balance) -> fingerprint account date amount description balance occurrence
                candidate = Map.lookup key originalKeys
                initialResolution
                    | Just existing <- candidate, Just _ <- normalized.rowBalance = Duplicate existing FingerprintMatch
                    | otherwise = Unresolved


fingerprint :: AccountId -> Day -> Money -> Text -> Maybe Money -> Int -> ObservationFingerprint
fingerprint (Id account) date amount description balance occurrence =
    sha256Text (frameFields fields)
    where
        fields =
            [ UUID.toText account
            , T.show date
            , renderMoney amount
            , description
            , maybe "" renderMoney balance
            , T.show occurrence
            ]
        renderMoney value = T.show (currency value) <> ":" <> T.show (minor value)


inferredCoverage :: [Observation] -> Maybe Coverage
inferredCoverage imported = case map (rowDate . observationNormalized) imported of
    [] -> Nothing
    date : dates ->
        let
            (start, end) = foldl' (\(low, high) current -> (min low current, max high current)) (date, date) dates
        in
            InferredCoverage <$> mkDateRange start end


applyEvent :: IngestionState -> IngestionEvent -> IngestionState
applyEvent (IngestionState profiles batches observations) event = case event of
    ImportProfileDefined ref contents -> IngestionState (Map.insert ref contents profiles) batches observations
    StatementImported batch imported ->
        IngestionState
            profiles
            (Map.insert (importId batch) batch batches)
            (foldl' (\known obs -> Map.insert (observationId obs) obs known) observations imported)
    ObservationIdentified i fact actor reason -> change i (withResolution (Identified fact actor reason))
    MatchCandidateRejected i fact _ ->
        change i (\observation -> observation {rejectedFacts = Set.insert fact observation.rejectedFacts})
    ObservationMarkedDuplicate i existing reason -> change i (withResolution (Duplicate existing (UserConfirmedDuplicate reason)))
    ObservationIgnored i reason -> change i (withResolution (Ignored reason))
    ObservationUnresolved i _ -> change i (withResolution Unresolved)
    where
        change i f = IngestionState profiles batches (Map.adjust f i observations)
        withResolution newResolution observation = observation {resolution = newResolution}
