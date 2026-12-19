module Interface.Presenter.Evidence.Search (presentOriginal) where

import Data.Char (isControl)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, diffUTCTime)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState, bookEvidence, bookLegalRules, bookStorage)
import Domain.Shared.Id (Id (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Cli.Originals
import Interface.Catalog.Language (Language)
import Interface.Presenter.LegalRule.Review
import Query.EvidenceSearch

import Domain.Evidence qualified as E
import Domain.LegalRule qualified as L
import Domain.Preservation qualified as P
import Domain.Storage qualified as S


presentOriginal :: Language -> UTCTime -> BookState -> E.EvidenceId -> [Text]
presentOriginal lang now state key@(Id uuid) = case E.findEvidence key (bookEvidence state) >>= projectEvidence state of
    Nothing -> [unknownFieldText lang]
    Just row ->
        let
            (practice, assessment) = searchBasis state (original row)
            missing = unknownFieldText lang
        in
            [ T.unwords
                [ UUID.toText uuid
                , maybe missing T.show (transactionDay row)
                , maybe missing T.show (amount row)
                , maybe missing (T.filter (not . isControl)) (counterparty row)
                ]
            , T.unwords
                [practiceLabelText lang, maybe missing (arrangementText lang . P.declaredArrangement) practice]
            ]
                <> maybe [noDecisionText lang] decision assessment
                <> [ T.unwords
                        [ displayIdAmong providerIds (S.locationStorage (S.locationInput l))
                        , pastObservationText lang
                        , availabilityText lang (S.observedAvailability o)
                        , T.show (S.observedAt o)
                        , elapsedText lang (max 0 (floor (diffUTCTime now (S.observedAt o))))
                        ]
                   | l <- S.findActiveLocationsOf key (bookStorage state)
                   , Just o <- [S.currentObservation l]
                   ]
    where
        providerIds = map S.storageId (S.findAllStorage (bookStorage state))
        decision a =
            T.unwords
                [ priorDecisionText lang
                , T.show (P.complianceEvaluatedAt a)
                , complianceText lang (P.complianceResult a)
                ]
                : concatMap basis (P.complianceRules a)
        basis (L.LegalRuleRef i version _) = case L.findAdoptedRule i version (bookLegalRules state) of
            Nothing -> [missingSourceText lang]
            Just rule -> let row = presentRuleBasis lang rule in [basisRule row, basisSource row, basisCheck row]
