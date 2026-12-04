{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 会計判断。確定時に仕訳下書きと同じトランザクションのイベントを決定する（設計書 6.7）。
module Owl.Domain.Decision
    ( DecisionId
    , DecisionKind (..)
    , Outcome (..)
    , Amends (..)
    , EstimateBasis (..)
    , Calculation (..)
    , DecisionInput (..)
    , JournalTarget (..)
    , DecisionStatus (..)
    , AccountingDecision
    , decisionId
    , decisionInput
    , decisionReason
    , decisionPolicy
    , decisionBasedOn
    , decisionUsedDefaultReason
    , decisionBasisFacts
    , decisionIsManual
    , decisionOutcome
    , decisionChange
    , decisionStatus
    , DecisionState
    , emptyDecisionState
    , findDecision
    , confirmedDecisionsForFact
    , allDecisions
    , StaleReason (..)
    , staleDecisions
    , DecisionContext (..)
    , DecisionCommand (..)
    , DecisionEvent (..)
    , DecisionEffect (..)
    , DecisionError (..)
    , decide
    , applyEvent
    )
where

import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Change (ChangeCategory (..))
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Money, RoundingResult)
import Owl.Domain.Shared.Reason (Reason, mkReason)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Owl.Domain.Shared.Validation

import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ledger.Journal qualified as Journal
import Owl.Domain.Policy qualified as Policy


type DecisionId = Id 'KDecision


data DecisionKind = Recognition | NonRecognition | Measurement | Classification | Estimate | Settlement
    deriving stock (Data, Eq, Generic, Show)


-- | 生成すべき仕訳明細と訂正の方式（6.17.6）、または認識しないこと。
data Outcome = Postings (NonEmpty Journal.LineInput) (Maybe Amends) | NoPosting (Maybe Text)
    deriving stock (Data, Eq, Generic, Show)


-- | 訂正の方式。対象はグループの根（K1）。
data Amends = AmendsByCorrection Journal.EntryId | AmendsByAdjustment Journal.EntryId
    deriving stock (Data, Eq, Generic, Show)


data EstimateBasis = EstimateBasis
    { estimateName :: Text
    , estimateValue :: Rational
    , estimateUnit :: Text
    , estimateAssumptions :: [Text]
    , estimateEffectiveOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


data Calculation = Calculation
    { calculationMethod :: Text
    , calculationInputs :: [(Text, Rational)]
    , calculationSteps :: [Text]
    , calculationResult :: Money
    , calculationRounding :: Maybe RoundingResult
    }
    deriving stock (Data, Eq, Generic, Show)


data DecisionInput = DecisionInput
    { inputSubjects :: NonEmpty EntityRef
    , inputKind :: DecisionKind
    , inputTreatment :: Policy.Treatment
    , inputOutcome :: Outcome
    , inputReason :: Maybe Reason
    , inputBasisFacts :: [(Text, Text)]
    , inputEstimates :: [EstimateBasis]
    , inputCalculation :: Maybe Calculation
    , inputActor :: Actor
    , inputDecidedOn :: Day
    , inputEffectiveOn :: Day
    , inputManual :: Bool
    , inputChange :: Maybe ChangeCategory
    -- ^ 会計上の変更区分（6.17.3）。改訂・訂正では必須（C1, C2）。利用者が選び、推定しない（C6）
    }
    deriving stock (Data, Eq, Generic, Show)


data JournalTarget = JournalTarget
    { targetEntry :: Journal.EntryId
    , targetKind :: Journal.EntryKind
    , targetDescription :: Text
    , targetPost :: Bool
    , targetPostingKey :: Maybe Journal.PostingKey
    , targetReversals :: [Journal.EntryId]
    -- ^ 訂正で取り消すグループの各仕訳の反対仕訳の識別子（'Journal.correctionGroup' の順）。訂正以外では空
    }
    deriving stock (Data, Eq, Generic, Show)


data DecisionStatus = Proposed | Confirmed | Superseded DecisionId Reason | Withdrawn Reason
    deriving stock (Data, Eq, Generic, Show)


data AccountingDecision = AccountingDecision
    { decisionKey :: DecisionId
    , recordedInput :: DecisionInput
    , recordedReason :: Reason
    , appliedPolicy :: Maybe PolicyRef
    , factRevisions :: Map Fact.FactId Integer
    , recordedStatus :: DecisionStatus
    }
    deriving stock (Data, Eq, Generic, Show)


decisionId :: AccountingDecision -> DecisionId
decisionId = (.decisionKey)


decisionInput :: AccountingDecision -> DecisionInput
decisionInput = (.recordedInput)


decisionReason :: AccountingDecision -> Reason
decisionReason = (.recordedReason)


decisionPolicy :: AccountingDecision -> Maybe PolicyRef
decisionPolicy = (.appliedPolicy)


decisionBasedOn :: AccountingDecision -> Map Fact.FactId Integer
decisionBasedOn = (.factRevisions)


decisionUsedDefaultReason :: AccountingDecision -> Bool
decisionUsedDefaultReason = isNothing . inputReason . decisionInput


decisionBasisFacts :: AccountingDecision -> [(Text, Text)]
decisionBasisFacts = inputBasisFacts . decisionInput


decisionIsManual :: AccountingDecision -> Bool
decisionIsManual = inputManual . decisionInput


decisionOutcome :: AccountingDecision -> Outcome
decisionOutcome = inputOutcome . decisionInput


decisionChange :: AccountingDecision -> Maybe ChangeCategory
decisionChange = inputChange . decisionInput


decisionStatus :: AccountingDecision -> DecisionStatus
decisionStatus = (.recordedStatus)


newtype DecisionState = DecisionState (Map DecisionId AccountingDecision)
    deriving stock (Data, Eq, Generic, Show)


emptyDecisionState :: DecisionState
emptyDecisionState = DecisionState Map.empty


findDecision :: DecisionId -> DecisionState -> Maybe AccountingDecision
findDecision i (DecisionState decisions) = Map.lookup i decisions


allDecisions :: DecisionState -> [AccountingDecision]
allDecisions (DecisionState decisions) = Map.elems decisions


confirmedDecisionsForFact :: Fact.FactId -> DecisionState -> Set.Set DecisionId
confirmedDecisionsForFact fact = Set.fromList . map decisionId . filter recognizes . allDecisions
    where
        recognizes decision =
            Map.member fact (decisionBasedOn decision)
                && case decision.recordedStatus of
                    (Confirmed; Superseded {}) -> True
                    _ -> False


data StaleReason
    = FactRevisionChanged Fact.FactId Integer Integer
    | DecisionFactRetracted Fact.FactId
    | DecisionFactMissing Fact.FactId
    | ErrorAssessmentNotCurrent (Id 'KAssessment)
    deriving stock (Data, Eq, Generic, Show)


staleDecisions
    :: Fact.FactState -> (Id 'KAssessment -> Bool) -> DecisionState -> [(DecisionId, StaleReason)]
staleDecisions facts isConfirmedError (DecisionState decisions) =
    [ (decisionId decision, ErrorAssessmentNotCurrent i)
    | decision <- Map.elems decisions
    , decisionStatus decision == Confirmed
    , Just (ErrorCorrection assessments) <- [decisionChange decision]
    , i <- toList assessments
    , not (isConfirmedError i)
    ]
        <> [ (decisionId decision, reason)
           | decision <- Map.elems decisions
           , decisionStatus decision == Confirmed
           , (fact, version) <- Map.toList (decisionBasedOn decision)
           , reason <- case Fact.findFact fact facts of
                Nothing -> [DecisionFactMissing fact]
                Just found -> case Fact.factStatus found of
                    Fact.Retracted _ _ -> [DecisionFactRetracted fact]
                    _ ->
                        let
                            current = Fact.revisionNumber (Fact.currentRevision found)
                        in
                            [FactRevisionChanged fact version current | version /= current]
           ]


data DecisionContext = DecisionContext
    { decisionFacts :: Fact.FactState
    , decisionPolicies :: Policy.PolicyState
    , otherSubjectExists :: EntityRef -> Bool
    , decisionPostingContext :: Journal.PostingContext
    , decisionLedger :: Journal.LedgerState
    , isConfirmedErrorAssessment :: Id 'KAssessment -> Bool
    -- ^ 確定した誤謬の評価で、結論が誤謬に当たらないでないもの（C3）
    }


data DecisionCommand
    = ProposeDecision DecisionId DecisionInput
    | ConfirmDecision DecisionId (Maybe JournalTarget)
    | RecordDecision DecisionId DecisionInput (Maybe JournalTarget)
    | WithdrawProposal DecisionId Reason
    | SupersedeDecision DecisionId DecisionId DecisionInput Reason (Maybe JournalTarget)
    deriving stock (Data, Eq, Generic, Show)


data DecisionEvent
    = DecisionProposed AccountingDecision
    | DecisionConfirmed DecisionId
    | DecisionProposalWithdrawn DecisionId Reason
    | DecisionSuperseded DecisionId DecisionId Reason
    deriving stock (Data, Eq, Generic, Show)


data DecisionEffect = DecisionChanged DecisionEvent | DecisionJournal Journal.JournalEvent
    deriving stock (Data, Eq, Generic, Show)


data DecisionError
    = DuplicateDecisionId DecisionId
    | DecisionNotFound DecisionId
    | DecisionNotProposed DecisionId
    | DecisionNotConfirmed DecisionId
    | DecisionPostingError Journal.JournalError
    | DecisionSubjectUnavailable EntityRef
    | ManualDecisionRequired
    | DecisionReasonRequired
    | InvalidDecisionOutcome
    | MissingJournalTarget
    | UnexpectedJournalTarget
    | DecisionBasisChanged
    | ChangeCategoryRequired
    | ErrorAssessmentUnavailable (Id 'KAssessment)
    | PolicyChangeMismatch PolicyRef (Maybe PolicyRef)
    | EstimateChangeOnKind DecisionKind
    | AmendmentRequiresPosting
    deriving stock (Data, Eq, Generic, Show)


decide
    :: DecisionContext -> DecisionCommand -> DecisionState -> Either [DecisionError] [DecisionEffect]
decide context command state = case command of
    ProposeDecision i input -> do
        proposal <- proposeDecision context state i input
        pure [DecisionChanged (DecisionProposed proposal)]
    ConfirmDecision i target -> do
        decision <- findWithStatus Proposed DecisionNotProposed i
        confirmDecision context decision target
    RecordDecision i input target -> recordDecision i input target
    WithdrawProposal i reason ->
        [DecisionChanged (DecisionProposalWithdrawn i reason)]
            <$ findWithStatus Proposed DecisionNotProposed i
    SupersedeDecision old new input reason target -> do
        previous <- findWithStatus Confirmed DecisionNotConfirmed old
        toEither (validateRevision (inputKind (decisionInput previous)) (inputChange input))
        effects <-
            recordDecision new (input {inputReason = Just (fromMaybe reason input.inputReason)}) target
        pure (effects <> [DecisionChanged (DecisionSuperseded old new reason)])
    where
        findWithStatus expected wrongStatus i = case findDecision i state of
            Nothing -> Left [DecisionNotFound i]
            Just existing
                | decisionStatus existing == expected -> Right existing
                | otherwise -> Left [wrongStatus i]
        recordDecision i input target = do
            proposal <- proposeDecision context state i input
            confirmed <- confirmDecision context proposal target
            pure (DecisionChanged (DecisionProposed proposal) : confirmed)


{- | 改訂には変更区分が要り（C1）、見積りの変更で改訂できるのは見積り・測定の判断だけ（C5）。
区分は利用者が選び、事実の改訂の種類などから推定しない（C6）。
-}
validateRevision :: DecisionKind -> Maybe ChangeCategory -> Validation [DecisionError] ()
validateRevision previous = \case
    Nothing -> failure [ChangeCategoryRequired]
    Just EstimateChange -> check (previous `elem` [Estimate, Measurement]) (EstimateChangeOnKind previous)
    Just _ -> ok ()


{- | 変更区分と記録の内容の矛盾（C2〜C4）。訂正・差額修正には区分が要る。
誤謬の訂正は確定した誤謬の評価を参照し、方針の変更は判断に適用される版を指す。
-}
validateChange
    :: DecisionContext -> DecisionInput -> Maybe PolicyRef -> Validation [DecisionError] ()
validateChange context input applied = case inputChange input of
    Nothing -> check (not amending) ChangeCategoryRequired
    Just (ErrorCorrection assessments) ->
        traverse_
            (\i -> check (isConfirmedErrorAssessment context i) (ErrorAssessmentUnavailable i))
            assessments
    Just (PolicyChange version) -> check (Just version == applied) (PolicyChangeMismatch version applied)
    Just _ -> ok ()
    where
        amending = case inputOutcome input of
            Postings _ (Just _) -> True
            _ -> False


policyFor :: DecisionContext -> DecisionInput -> Maybe Policy.PolicyVersion
policyFor context input = Policy.applicablePolicy (inputEffectiveOn input) (decisionPolicies context)


validateSubjects
    :: DecisionContext -> NonEmpty EntityRef -> Validation [DecisionError] (Map Fact.FactId Integer)
validateSubjects context = fmap (Map.unions . toList) . traverse validate
    where
        validate ref = case ref of
            RefFact i -> case Fact.findFact i (decisionFacts context) of
                Just fact
                    | Fact.factStatus fact == Fact.Confirmed ->
                        ok (Map.singleton i (Fact.revisionNumber (Fact.currentRevision fact)))
                _ -> failure [DecisionSubjectUnavailable ref]
            _ -> Map.empty <$ check (otherSubjectExists context ref) (DecisionSubjectUnavailable ref)


proposeDecision
    :: DecisionContext
    -> DecisionState
    -> DecisionId
    -> DecisionInput
    -> Either [DecisionError] AccountingDecision
proposeDecision context (DecisionState decisions) i input =
    toEither $
        (\reason basedOn -> AccountingDecision i input reason ref basedOn Proposed)
            <$> ( check (Map.notMember i decisions) (DuplicateDecisionId i)
                    *> check (isJust policySupports || inputManual input) ManualDecisionRequired
                    *> check validOutcome InvalidDecisionOutcome
                    *> validateReason
                    <* validateChange context input ref
                )
            <*> validateSubjects context (inputSubjects input)
    where
        policy = policyFor context input
        ref = Policy.versionRef <$> policy
        treatment = inputTreatment input
        policySupports = do
            version <- policy
            if Set.member treatment (Policy.supportedTreatments (Policy.versionContent version))
                then Just (Policy.versionRef version)
                else Nothing
        nonRecognition = inputKind input == NonRecognition
        validOutcome = case inputOutcome input of
            Postings _ _ -> not nonRecognition && treatment /= Policy.NoEntry
            NoPosting _ -> True
        validateReason = case inputReason input of
            Just reason -> ok reason
            Nothing -> case policySupports of
                Just version | not (nonRecognition || inputManual input) ->
                    case mkReason ("Routine treatment under " <> displayPolicyRef version <> ": " <> T.pack (show treatment)) of
                        Right reason -> ok reason
                        Left _ -> failure [DecisionReasonRequired]
                _ -> failure [DecisionReasonRequired]


confirmDecision
    :: DecisionContext
    -> AccountingDecision
    -> Maybe JournalTarget
    -> Either [DecisionError] [DecisionEffect]
confirmDecision context decision target = do
    current <- toEither (validateSubjects context (inputSubjects input))
    _ <-
        toEither
            (check (current == decisionBasedOn decision && ref == decisionPolicy decision) DecisionBasisChanged)
    journals <- case (decisionOutcome decision, target) of
        (NoPosting _, Nothing) -> Right []
        (NoPosting _, Just _) -> Left [UnexpectedJournalTarget]
        (Postings _ _, Nothing) -> Left [MissingJournalTarget]
        (Postings _ (Just _), Just journalTarget)
            | not (targetPost journalTarget) -> Left [AmendmentRequiresPosting]
        (Postings lines' amends, Just journalTarget) -> planJournal context decision journalTarget lines' amends
    pure (DecisionChanged (DecisionConfirmed (decisionId decision)) : map DecisionJournal journals)
    where
        input = decisionInput decision
        ref = Policy.versionRef <$> policyFor context input


planJournal
    :: DecisionContext
    -> AccountingDecision
    -> JournalTarget
    -> NonEmpty Journal.LineInput
    -> Maybe Amends
    -> Either [DecisionError] [Journal.JournalEvent]
planJournal context decision target lines' (Just amends) =
    first (map DecisionPostingError) $ case amends of
        AmendsByAdjustment root ->
            Journal.decide
                posting
                (Journal.Adjust i (draftFrom decision target lines' (Journal.AdjustmentOf root sources)))
                ledger
        AmendsByCorrection root ->
            Journal.decide
                posting
                ( Journal.Correct
                    (targetReversals target)
                    i
                    (draftFrom decision target lines' (Journal.CorrectionOf root (decisionReason decision) sources))
                )
                ledger
    where
        posting = decisionPostingContext context
        ledger = decisionLedger context
        i = targetEntry target
        sources = decisionId decision :| []
planJournal context decision target lines' Nothing = first (map DecisionPostingError) $ do
    drafts <- Journal.decide posting (Journal.CreateDraft i draft) ledger
    let
        drafted = foldl' Journal.applyEvent ledger drafts
    case Journal.findEntry i drafted of
        Nothing -> Left [Journal.EntryNotFound i]
        Just entry -> case Journal.validatePostingLines (Journal.chart posting) entry of
            [] ->
                if targetPost target
                    then (drafts <>) <$> Journal.decide posting (Journal.Post i []) drafted
                    else Right drafts
            violations -> Left violations
    where
        posting = decisionPostingContext context
        ledger = decisionLedger context
        i = targetEntry target
        draft = draftFrom decision target lines' (Journal.FromDecisions (decisionId decision :| []))


draftFrom
    :: AccountingDecision
    -> JournalTarget
    -> NonEmpty Journal.LineInput
    -> Journal.Origin
    -> Journal.DraftInput
draftFrom decision target lines' source =
    Journal.DraftInput
        { Journal.diKind = targetKind target
        , Journal.diDate = inputEffectiveOn (decisionInput decision)
        , Journal.diDescription = targetDescription target
        , Journal.diLines = toList lines'
        , Journal.diOrigin = source
        , Journal.diPostingKey =
            Just (maybe (Journal.PostingKey ("dec:" <> UUID.toText uuid <> ":1")) id (targetPostingKey target))
        }
    where
        Id uuid = decisionId decision


applyEvent :: DecisionState -> DecisionEvent -> DecisionState
applyEvent (DecisionState decisions) event = DecisionState $ case event of
    DecisionProposed decision -> Map.insert (decisionId decision) decision decisions
    DecisionConfirmed i -> Map.adjust (setStatus Confirmed) i decisions
    DecisionProposalWithdrawn i reason -> Map.adjust (setStatus (Withdrawn reason)) i decisions
    DecisionSuperseded old new reason -> Map.adjust (setStatus (Superseded new reason)) old decisions
    where
        setStatus status decision = decision {recordedStatus = status}
