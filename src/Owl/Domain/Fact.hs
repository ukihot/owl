{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実・その改訂と関係（設計書 6.5）。
module Owl.Domain.Fact
    ( FactId
    , FactDates (..)
    , FactKind (..)
    , FactContent (..)
    , FactOrigin (..)
    , InitialFactStatus (..)
    , FactStatus (..)
    , Revision
    , revisionNumber
    , revisionContent
    , revisionReason
    , BusinessEvent
    , factId
    , factOrigin
    , factStatus
    , factRevisions
    , currentRevision
    , FactRelationKind (..)
    , FactLinkStatus (..)
    , FactLink
    , factLinkId
    , factLinkFrom
    , factLinkTo
    , factLinkKind
    , factLinkAmount
    , factLinkStatus
    , FactState
    , emptyFactState
    , findFact
    , allFacts
    , findRevision
    , findFactLink
    , activeFactLinks
    , allFactLinks
    , FactContext (..)
    , FactCommand (..)
    , FactEvent (..)
    , FactError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Money)
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Shared.Validation


type FactId = Id 'KFact


data FactDates = FactDates
    { occurredOn :: Day
    , contractedOn :: Maybe Day
    , invoicedOn :: Maybe Day
    , settledOn :: Maybe Day
    , availableOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


data FactKind
    = Sale
    | Purchase
    | Receipt
    | Payment
    | ResourceAcquisition
    | ResourceDisposal
    | Borrowing
    | Repayment
    | Transfer
    | CapitalContribution
    | OwnerContribution
    | OwnerDrawing
    | Return
    | Refund
    | OtherFact Text
    deriving stock (Data, Eq, Generic, Show)


data FactContent = FactContent
    { kind :: FactKind
    , dates :: FactDates
    , description :: Text
    , counterparty :: Maybe Text
    , amount :: Money
    , items :: [Text]
    , contract :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data FactOrigin = Observed (NonEmpty (Id 'KObservation)) | Manual Reason
    deriving stock (Data, Eq, Generic, Show)


data InitialFactStatus = AsDraft | AsConfirmed
    deriving stock (Data, Eq, Generic, Show)


data FactStatus = Draft | Confirmed | Retracted Reason
    deriving stock (Data, Eq, Generic, Show)


data Revision = Revision Integer FactContent (Maybe Reason)
    deriving stock (Data, Eq, Generic, Show)


revisionNumber :: Revision -> Integer
revisionNumber (Revision n _ _) = n


revisionContent :: Revision -> FactContent
revisionContent (Revision _ content _) = content


revisionReason :: Revision -> Maybe Reason
revisionReason (Revision _ _ reason) = reason


data BusinessEvent = BusinessEvent
    { factKey :: FactId
    , recordedOrigin :: FactOrigin
    , recordedStatus :: FactStatus
    , revisions :: NonEmpty Revision
    }
    deriving stock (Data, Eq, Generic, Show)


factId :: BusinessEvent -> FactId
factId = (.factKey)


factOrigin :: BusinessEvent -> FactOrigin
factOrigin = (.recordedOrigin)


factStatus :: BusinessEvent -> FactStatus
factStatus = (.recordedStatus)


factRevisions :: BusinessEvent -> NonEmpty Revision
factRevisions = (.revisions)


currentRevision :: BusinessEvent -> Revision
currentRevision = NE.head . factRevisions


data FactRelationKind = Settles | Returns | Refunds | RelatedTo
    deriving stock (Data, Eq, Generic, Show)


data FactLinkStatus = FactLinkActive | FactLinkRevokedStatus Reason
    deriving stock (Data, Eq, Generic, Show)


data FactLink = FactLink (Id 'KLink) FactId FactId FactRelationKind (Maybe Money) FactLinkStatus
    deriving stock (Data, Eq, Generic, Show)


factLinkId :: FactLink -> Id 'KLink
factLinkId (FactLink i _ _ _ _ _) = i


factLinkFrom :: FactLink -> FactId
factLinkFrom (FactLink _ from _ _ _ _) = from


factLinkTo :: FactLink -> FactId
factLinkTo (FactLink _ _ to _ _ _) = to


factLinkKind :: FactLink -> FactRelationKind
factLinkKind (FactLink _ _ _ relation _ _) = relation


factLinkAmount :: FactLink -> Maybe Money
factLinkAmount (FactLink _ _ _ _ value _) = value


factLinkStatus :: FactLink -> FactLinkStatus
factLinkStatus (FactLink _ _ _ _ _ status) = status


data FactState = FactState
    { facts :: Map FactId BusinessEvent
    , discardedFacts :: Set FactId
    , factLinks :: Map (Id 'KLink) FactLink
    }
    deriving stock (Data, Eq, Generic, Show)


emptyFactState :: FactState
emptyFactState = FactState Map.empty Set.empty Map.empty


findFact :: FactId -> FactState -> Maybe BusinessEvent
findFact i = Map.lookup i . facts


allFacts :: FactState -> [BusinessEvent]
allFacts = Map.elems . facts


findRevision :: FactId -> Integer -> FactState -> Maybe Revision
findRevision i n state = find ((== n) . revisionNumber) . factRevisions =<< findFact i state


findFactLink :: Id 'KLink -> FactState -> Maybe FactLink
findFactLink i = Map.lookup i . factLinks


activeFactLinks :: FactState -> [FactLink]
activeFactLinks = filter ((== FactLinkActive) . factLinkStatus) . allFactLinks


-- | 取り消された関係も含むすべての関係（取消済みの関係も参照・説明できるように）。
allFactLinks :: FactState -> [FactLink]
allFactLinks = Map.elems . factLinks


newtype FactContext = FactContext {observationExists :: Id 'KObservation -> Bool}


data FactCommand
    = RecordFact FactId InitialFactStatus FactOrigin FactContent
    | EditDraftFact FactId FactContent
    | DiscardDraftFact FactId
    | ConfirmFact FactId
    | ReviseFact FactId FactContent Reason
    | RetractFact FactId Reason
    | LinkFacts (Id 'KLink) FactId FactId FactRelationKind (Maybe Money)
    | RevokeFactLink (Id 'KLink) Reason
    deriving stock (Data, Eq, Generic, Show)


data FactEvent
    = FactRecorded BusinessEvent
    | DraftFactEdited FactId FactContent
    | DraftFactDiscarded FactId
    | FactConfirmed FactId
    | FactRevised FactId Revision
    | FactRetracted FactId Reason
    | FactsLinked FactLink
    | FactLinkRevoked (Id 'KLink) Reason
    deriving stock (Data, Eq, Generic, Show)


data FactError
    = DuplicateFactId FactId
    | FactNotFound FactId
    | FactNotDraft FactId
    | FactNotConfirmed FactId
    | ObservationNotFound (Id 'KObservation)
    | DuplicateFactLinkId (Id 'KLink)
    | FactLinkNotFound (Id 'KLink)
    | FactLinkAlreadyRevoked (Id 'KLink)
    | SelfFactLink FactId
    | DuplicateFactRelation (Id 'KLink)
    | CyclicSettlement FactId FactId
    deriving stock (Data, Eq, Generic, Show)


decide :: FactContext -> FactCommand -> FactState -> Either [FactError] [FactEvent]
decide ctx command state = fmap (: []) . toEither $ case command of
    RecordFact i initial origin content -> recordFact ctx state i initial origin content
    EditDraftFact i content -> DraftFactEdited i content <$ validateFactStatus state Draft FactNotDraft i
    DiscardDraftFact i -> DraftFactDiscarded i <$ validateFactStatus state Draft FactNotDraft i
    ConfirmFact i -> FactConfirmed i <$ validateFactStatus state Draft FactNotDraft i
    ReviseFact i content reason -> reviseFact content reason <$> validateFactStatus state Confirmed FactNotConfirmed i
    RetractFact i reason -> FactRetracted i reason <$ validateFactStatus state Confirmed FactNotConfirmed i
    LinkFacts i from to relation value -> linkFacts state i from to relation value
    RevokeFactLink i reason -> revokeFactLink state i reason


recordFact
    :: FactContext
    -> FactState
    -> FactId
    -> InitialFactStatus
    -> FactOrigin
    -> FactContent
    -> Validation [FactError] FactEvent
recordFact ctx state i initial origin content =
    FactRecorded (BusinessEvent i origin status (Revision 1 content Nothing :| []))
        <$ (check unused (DuplicateFactId i) *> validateOrigin)
    where
        unused = Map.notMember i (facts state) && Set.notMember i (discardedFacts state)
        status = case initial of AsDraft -> Draft; AsConfirmed -> Confirmed
        validateOrigin = case origin of
            Manual _ -> ok ()
            Observed observations -> traverse_ (\obs -> check (observationExists ctx obs) (ObservationNotFound obs)) observations


validateFactStatus
    :: FactState -> FactStatus -> (FactId -> FactError) -> FactId -> Validation [FactError] BusinessEvent
validateFactStatus state required invalid i = case findFact i state of
    Nothing -> failure [FactNotFound i]
    Just fact -> fact <$ check (factStatus fact == required) (invalid i)


reviseFact :: FactContent -> Reason -> BusinessEvent -> FactEvent
reviseFact content reason fact =
    FactRevised
        (factId fact)
        (Revision (revisionNumber (currentRevision fact) + 1) content (Just reason))


linkFacts
    :: FactState
    -> Id 'KLink
    -> FactId
    -> FactId
    -> FactRelationKind
    -> Maybe Money
    -> Validation [FactError] FactEvent
linkFacts state i from to relation value =
    FactsLinked (FactLink i from to relation value FactLinkActive)
        <$ ( check (Map.notMember i (factLinks state)) (DuplicateFactLinkId i)
                *> check (from /= to) (SelfFactLink from)
                *> validateFactStatus state Confirmed FactNotConfirmed from
                *> validateFactStatus state Confirmed FactNotConfirmed to
                *> maybe (ok ()) (failure . (: []) . DuplicateFactRelation . factLinkId) (find sameRelation active)
                *> check (relation /= Settles || from == to || not (reaches to from active)) (CyclicSettlement from to)
           )
    where
        active = activeFactLinks state
        sameRelation link =
            factLinkKind link == relation
                && ( (factLinkFrom link == from && factLinkTo link == to)
                        || (relation == RelatedTo && factLinkFrom link == to && factLinkTo link == from)
                   )


reaches :: FactId -> FactId -> [FactLink] -> Bool
reaches start target links = visit Set.empty [start]
    where
        successors =
            Map.fromListWith
                (<>)
                [(factLinkFrom link, [factLinkTo link]) | link <- links, factLinkKind link == Settles]
        visit _ [] = False
        visit seen (i : rest)
            | i == target = True
            | Set.member i seen = visit seen rest
            | otherwise = visit (Set.insert i seen) (Map.findWithDefault [] i successors <> rest)


revokeFactLink :: FactState -> Id 'KLink -> Reason -> Validation [FactError] FactEvent
revokeFactLink state i reason = case findFactLink i state of
    Nothing -> failure [FactLinkNotFound i]
    Just link ->
        FactLinkRevoked i reason <$ check (factLinkStatus link == FactLinkActive) (FactLinkAlreadyRevoked i)


applyEvent :: FactState -> FactEvent -> FactState
applyEvent state = \case
    FactRecorded fact -> state {facts = Map.insert (factId fact) fact (facts state)}
    DraftFactEdited i content ->
        changeFact i \fact -> fact {revisions = Revision 1 content Nothing :| []}
    DraftFactDiscarded i -> state {facts = Map.delete i (facts state), discardedFacts = Set.insert i (discardedFacts state)}
    FactConfirmed i -> changeFact i (setStatus Confirmed)
    FactRevised i rev ->
        changeFact i \fact -> fact {revisions = rev NE.<| fact.revisions}
    FactRetracted i reason -> changeFact i (setStatus (Retracted reason))
    FactsLinked link -> state {factLinks = Map.insert (factLinkId link) link (factLinks state)}
    FactLinkRevoked i reason -> state {factLinks = Map.adjust (revoke reason) i (factLinks state)}
    where
        changeFact i f = state {facts = Map.adjust f i (facts state)}
        setStatus status fact = fact {recordedStatus = status}
        revoke reason (FactLink i from to relation value _) = FactLink i from to relation value (FactLinkRevokedStatus reason)
