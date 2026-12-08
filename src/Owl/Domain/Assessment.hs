-- | 誤謬と重要性の評価（設計書 6.17.4）。
module Owl.Domain.Assessment
    ( AssessmentId
    , Assessment
    , AssessmentState
    , AssessmentContext (..)
    , AssessmentInput (..)
    , ContentInput (..)
    , AssessmentContent (..)
    , Answer (..)
    , ErrorConclusion (..)
    , Materiality (..)
    , Measure (..)
    , measureRatio
    , FactorKind (..)
    , QualitativeFactor (..)
    , AffectedPeriod (..)
    , ReportStage (..)
    , AssessmentStatus (..)
    , AssessmentCommand (..)
    , AssessmentEvent (..)
    , AssessmentError (..)
    , emptyAssessments
    , findAssessment
    , allAssessments
    , assessmentId
    , assessmentContent
    , assessmentPeriods
    , assessmentStatus
    , assessmentPolicy
    , assessmentReason
    , assessmentActor
    , assessmentDay
    , assessmentStandards
    , isConfirmedError
    , staleMateriality
    , priorPeriodErrorsWithoutMateriality
    , materialPriorPeriodErrors
    , judgedPriorPeriodErrors
    , decide
    , applyEvent
    )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.Fact (FactError, KnowledgeInput, KnownOn, knownOn)
import Owl.Domain.Period.FiscalYear (PeriodId)
import Owl.Domain.Policy (StandardRef)
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Money, minor)
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Ref (EntityRef)
import Owl.Domain.Shared.Validation (toEither)


type AssessmentId = Id 'KAssessment


data Answer = Yes Reason | No Reason | Undetermined Reason
    deriving stock (Data, Eq, Generic, Show)


data ErrorConclusion = PriorPeriodError | CurrentPeriodError | NotAnError
    deriving stock (Data, Eq, Generic, Show)


data Materiality = Material | NotMaterial
    deriving stock (Data, Eq, Generic, Show)


data FactorKind
    = TurnsProfitIntoLoss
    | ChangesTrend
    | Fraud
    | LegalViolation
    | RelatedParty
    | EarningsManagement
    | AffectsUsersDecisions
    | OtherFactor Text
    deriving stock (Data, Eq, Generic, Show)


data QualitativeFactor = QualitativeFactor FactorKind Bool Text
    deriving stock (Data, Eq, Generic, Show)


data Measure = Measure Text Money Text Money
    deriving stock (Data, Eq, Generic, Show)


measureRatio :: Measure -> Maybe Rational
measureRatio (Measure _ amount _ benchmark)
    | minor benchmark == 0 = Nothing
    | otherwise = Just (minor amount % minor benchmark)


data ReportStage = Finalized | Approved | Issued
    deriving stock (Data, Eq, Generic, Ord, Show)


data AffectedPeriod = AffectedPeriod
    { affectedPeriod :: PeriodId
    , closedBy :: Maybe (Id 'KClose)
    , reportedIn :: [(Id 'KReport, ReportStage)]
    }
    deriving stock (Data, Eq, Generic, Show)


data ContentInput
    = ErrorInput (NonEmpty EntityRef) KnowledgeInput Answer Answer Answer ErrorConclusion
    | MaterialityInput (NonEmpty AssessmentId) [AssessmentId] [Measure] [QualitativeFactor] Materiality
    deriving stock (Data, Eq, Generic, Show)


data AssessmentContent
    = ErrorContent (NonEmpty EntityRef) KnownOn Answer Answer Answer ErrorConclusion [AffectedPeriod]
    | MaterialityContent (NonEmpty AssessmentId) [AssessmentId] [Measure] [QualitativeFactor] Materiality
    deriving stock (Data, Eq, Generic, Show)


data AssessmentInput = AssessmentInput ContentInput Reason [StandardRef] Actor Day
    deriving stock (Data, Eq, Generic, Show)


data AssessmentStatus = Proposed | Confirmed | Withdrawn Reason | Superseded AssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


data Assessment
    = Assessment
        AssessmentId
        AssessmentContent
        Reason
        [StandardRef]
        Actor
        Day
        (Maybe PolicyRef)
        AssessmentStatus
    deriving stock (Data, Eq, Generic, Show)


assessmentId :: Assessment -> AssessmentId
assessmentId (Assessment i _ _ _ _ _ _ _) = i


assessmentContent :: Assessment -> AssessmentContent
assessmentContent (Assessment _ c _ _ _ _ _ _) = c


assessmentPeriods :: Assessment -> [AffectedPeriod]
assessmentPeriods a = case assessmentContent a of
    ErrorContent _ _ _ _ _ _ ps -> ps
    MaterialityContent {} -> []


assessmentReason :: Assessment -> Reason
assessmentReason (Assessment _ _ why _ _ _ _ _) = why


assessmentStandards :: Assessment -> [StandardRef]
assessmentStandards (Assessment _ _ _ refs _ _ _ _) = refs


assessmentActor :: Assessment -> Actor
assessmentActor (Assessment _ _ _ _ actor _ _ _) = actor


assessmentDay :: Assessment -> Day
assessmentDay (Assessment _ _ _ _ _ date _ _) = date


assessmentPolicy :: Assessment -> Maybe PolicyRef
assessmentPolicy (Assessment _ _ _ _ _ _ p _) = p


assessmentStatus :: Assessment -> AssessmentStatus
assessmentStatus (Assessment _ _ _ _ _ _ _ s) = s


newtype AssessmentState = AssessmentState (Map AssessmentId Assessment)
    deriving stock (Data, Eq, Generic, Show)


emptyAssessments :: AssessmentState
emptyAssessments = AssessmentState Map.empty


findAssessment :: AssessmentId -> AssessmentState -> Maybe Assessment
findAssessment i (AssessmentState m) = Map.lookup i m


allAssessments :: AssessmentState -> [Assessment]
allAssessments (AssessmentState m) = Map.elems m


data AssessmentContext = AssessmentContext
    {periodFor :: EntityRef -> Maybe AffectedPeriod, policyOn :: Day -> Maybe PolicyRef}


data AssessmentCommand
    = ProposeAssessment AssessmentId AssessmentInput
    | ConfirmAssessment AssessmentId
    | WithdrawAssessment AssessmentId Reason
    | SupersedeAssessment AssessmentId AssessmentId AssessmentInput Reason
    deriving stock (Data, Eq, Generic, Show)


data AssessmentEvent
    = AssessmentProposed Assessment
    | AssessmentConfirmed AssessmentId
    | AssessmentWithdrawn AssessmentId Reason
    | AssessmentSuperseded AssessmentId AssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


data AssessmentError
    = InvalidSubject EntityRef
    | KnowledgeError FactError
    | InformationDidNotExist
    | ConflictsWithReportStage
    | InvalidErrorAssessment AssessmentId
    | DuplicateAssessment AssessmentId
    | UnknownAssessment AssessmentId
    | WrongAssessmentStatus AssessmentId
    deriving stock (Data, Eq, Generic, Show)


isConfirmedError :: AssessmentState -> AssessmentId -> Bool
isConfirmedError state i = case findAssessment i state of
    Just a
        | assessmentStatus a == Confirmed
        , ErrorContent _ _ _ _ _ conclusion _ <- assessmentContent a ->
            conclusion /= NotAnError
    _ -> False


staleMateriality :: AssessmentState -> [AssessmentId]
staleMateriality state =
    [ assessmentId a
    | a <- allAssessments state
    , assessmentStatus a == Confirmed
    , MaterialityContent targets others _ _ _ <- [assessmentContent a]
    , any (not . isConfirmedError state) (toList targets <> others)
    ]


-- | 重要性の判断がない、確定した過年度誤謬の評価（CHK-CHG-02）。
priorPeriodErrorsWithoutMateriality :: AssessmentState -> [AssessmentId]
priorPeriodErrorsWithoutMateriality state =
    [i | i <- priorPeriodErrors state, i `notElem` [t | (t, _) <- materialityJudgements state]]


-- | 重要と判断した、確定した過年度誤謬の評価（CHK-CHG-01）。
materialPriorPeriodErrors :: AssessmentState -> [AssessmentId]
materialPriorPeriodErrors state =
    [i | i <- priorPeriodErrors state, (i, Material) `elem` materialityJudgements state]


-- | 重要性の判断がある、確定した過年度誤謬の評価。修正再表示の前提（6.17.8）で、結論は問わない。
judgedPriorPeriodErrors :: AssessmentState -> [AssessmentId]
judgedPriorPeriodErrors state =
    [i | i <- priorPeriodErrors state, i `elem` map fst (materialityJudgements state)]


priorPeriodErrors :: AssessmentState -> [AssessmentId]
priorPeriodErrors state =
    [ assessmentId a
    | a <- allAssessments state
    , assessmentStatus a == Confirmed
    , ErrorContent _ _ _ _ _ PriorPeriodError _ <- [assessmentContent a]
    ]


-- | 確定した重要性の判断の対象と結論。
materialityJudgements :: AssessmentState -> [(AssessmentId, Materiality)]
materialityJudgements state =
    [ (t, conclusion)
    | a <- allAssessments state
    , assessmentStatus a == Confirmed
    , MaterialityContent targets _ _ _ conclusion <- [assessmentContent a]
    , t <- toList targets
    ]


decide
    :: AssessmentContext
    -> AssessmentCommand
    -> AssessmentState
    -> Either [AssessmentError] [AssessmentEvent]
decide ctx command state = case command of
    ProposeAssessment i input -> pure . AssessmentProposed <$> propose i input
    ConfirmAssessment i -> do
        a <- requireStatus i Proposed
        case assessmentContent a of
            MaterialityContent targets others _ _ _ -> validateTargets (toList targets <> others)
            _ -> pure ()
        pure [AssessmentConfirmed i]
    WithdrawAssessment i why -> [AssessmentWithdrawn i why] <$ requireStatus i Proposed
    SupersedeAssessment old new input why -> do
        _ <- requireStatus old Confirmed
        fresh <- propose new input
        pure [AssessmentProposed fresh, AssessmentConfirmed new, AssessmentSuperseded old new why]
    where
        requireStatus i status = case findAssessment i state of
            Nothing -> Left [UnknownAssessment i]
            Just a
                | assessmentStatus a == status -> Right a
                | otherwise -> Left [WrongAssessmentStatus i]
        propose i (AssessmentInput input why standards actor date) = do
            unless (findAssessment i state == Nothing) (Left [DuplicateAssessment i])
            content <- case input of
                ErrorInput refs timing existed obtainable reasonable conclusion -> do
                    known <- first (map KnowledgeError) (toEither (knownOn timing))
                    periods <-
                        nub . toList <$> traverse (\ref -> maybe (Left [InvalidSubject ref]) Right (periodFor ctx ref)) refs
                    let
                        reported = any (any ((>= Approved) . snd) . reportedIn) periods
                        errors =
                            [InformationDidNotExist | No _ <- [existed], conclusion /= NotAnError]
                                <> [ ConflictsWithReportStage
                                   | (conclusion == PriorPeriodError && not reported) || (conclusion == CurrentPeriodError && reported)
                                   ]
                    unless (null errors) (Left errors)
                    pure (ErrorContent refs known existed obtainable reasonable conclusion periods)
                MaterialityInput targets others amounts factors conclusion -> do
                    validateTargets (toList targets <> others)
                    pure (MaterialityContent targets others amounts factors conclusion)
            pure (Assessment i content why standards actor date (policyOn ctx date) Proposed)
        validateTargets ids = case [InvalidErrorAssessment i | i <- nub ids, not (isConfirmedError state i)] of
            [] -> Right ()
            errs -> Left errs


applyEvent :: AssessmentState -> AssessmentEvent -> AssessmentState
applyEvent (AssessmentState m) event = AssessmentState $ case event of
    AssessmentProposed a -> Map.insert (assessmentId a) a m
    AssessmentConfirmed i -> status i Confirmed
    AssessmentWithdrawn i why -> status i (Withdrawn why)
    AssessmentSuperseded i replacement why -> status i (Superseded replacement why)
    where
        status i s = Map.adjust (\(Assessment key c r refs a d p _) -> Assessment key c r refs a d p s) i m
