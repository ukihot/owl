-- | 記録時点の帳簿と、申告された認識時点の経済的事実（FR-HIS-013, FR-HIS-014）。
module Owl.Query.History
    ( RecordedAt (..)
    , HistoryError (..)
    , asRecordedAt
    , KnownFact (..)
    , knowledgeAt
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Book
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)

import Owl.Domain.Assessment qualified as A
import Owl.Domain.Fact qualified as Fact


data RecordedAt = AtTransaction (Id 'KTx) | AtTime UTCTime
    deriving stock (Eq, Show)


data HistoryError
    = UnknownTransaction (Id 'KTx)
    | InvalidLineage [LineageError]
    | InvalidTransaction TransactionError
    deriving stock (Eq, Show)


asRecordedAt :: RecordedAt -> [(TxHeader, [DomainEvent])] -> Either HistoryError BookState
asRecordedAt (AtTime _) [] = Right emptyBookState
asRecordedAt point history = do
    selected <- case point of
        AtTransaction target | Map.notMember target events -> Left (UnknownTransaction target)
        _ -> do
            ordered <- lineageOrder <$> first InvalidLineage (linearize (map fst history))
            pure $ case point of
                AtTransaction target -> foldr includeAncestors (Set.singleton target) ordered
                AtTime cutoff -> foldl' (includeRecorded cutoff) Set.empty ordered
    lineage <- case [h | (h, _) <- history, Set.member (txId h) selected] of
        [] -> Right []
        headers -> lineageOrder <$> first InvalidLineage (linearize headers)
    foldM replay emptyBookState lineage
    where
        events = Map.fromList [(txId h, es) | (h, es) <- history]
        replay state h = first InvalidTransaction (replayTransaction h (Map.findWithDefault [] (txId h) events) state)
        includeAncestors h ids
            | Set.member (txId h) ids = foldr Set.insert ids (txParents (txLink h))
            | otherwise = ids
        includeRecorded cutoff ids h
            | txRecordedAt h <= cutoff && all (`Set.member` ids) (txParents (txLink h)) =
                Set.insert (txId h) ids
            | otherwise = ids


data KnownFact
    = KnownRevision Fact.FactId Fact.Revision
    | KnownRetraction Fact.FactId Reason Fact.KnownOn
    | KnownErrorAssessment (Id 'KAssessment) Fact.KnownOn
    deriving stock (Eq, Show)


knowledgeAt :: Day -> BookState -> [KnownFact]
knowledgeAt date state =
    concatMap known (Fact.allFacts (bookFacts state))
        <> [ KnownErrorAssessment (A.assessmentId a) whenKnown
           | a <- A.allAssessments (bookAssessments state)
           , A.ErrorContent _ whenKnown _ _ _ _ _ <- [A.assessmentContent a]
           , knownBy whenKnown
           ]
    where
        known fact =
            [ KnownRevision (Fact.factId fact) rev
            | rev <- toList (Fact.factRevisions fact)
            , knownBy (Fact.revisionKnownOn rev)
            ]
                <> case Fact.factStatus fact of
                    Fact.Retracted why whenKnown | knownBy whenKnown -> [KnownRetraction (Fact.factId fact) why whenKnown]
                    _ -> []
        knownBy (Fact.Declared day) = day <= date
        knownBy (Fact.DefaultedToRecordedDay day) = day <= date
