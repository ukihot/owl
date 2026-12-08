{- | 報告版の系譜（FR-RPT-026、設計書 6.17.8）。元の版との関係・根拠の判断・承認と交付の経緯と、
各表示行の構成（実際に交付した数値、元の寄与、期間別影響額）を示す。
-}
module Owl.Query.ReportLineageView
    ( ReportLineageView (..)
    , LineComposition (..)
    , reportLineageView
    )
where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Owl.Domain.Decision (DecisionId)
import Owl.Domain.Reporting
import Owl.Domain.Shared.Id (LineId)
import Owl.Domain.Shared.Money (Money)


data ReportLineageView = ReportLineageView
    { lineageReport :: ReportId
    , lineageRelation :: ReportLineage
    , lineageAncestors :: [ReportId]
    -- ^ 元にした版から最初の版へ遡る順。
    , lineageAsReported :: Maybe ReportId
    -- ^ 修正した版なら、実際に交付した元の版（As-reported）。
    , lineageDecisions :: [DecisionId]
    , lineageApprovedOn :: Maybe Day
    , lineageIssuances :: [Issuance]
    , lineageLines :: [LineComposition]
    }
    deriving stock (Eq, Show)


data LineComposition = LineComposition
    { compositionKey :: Text
    , compositionLabel :: Text
    , compositionAsReported :: Maybe Money
    -- ^ 元の版の同じ表示行の数値。元の版にない行は Nothing。
    , compositionAmount :: Money
    , compositionContributions :: [(LineId, Money)]
    , compositionEffects :: [(DecisionId, Money)]
    }
    deriving stock (Eq, Show)


reportLineageView :: ReportId -> ReportState -> Maybe ReportLineageView
reportLineageView i reports = do
    saved <- findReport i reports
    let
        relation = reportLineage (finalizedEdition saved)
        asReported = amendedFrom relation >>= (`findReport` reports)
        reportedAmounts = Map.fromList [(figureKey f, figureAmount f) | f <- foldMap (flatten . figuresOf) asReported]
    pure
        ReportLineageView
            { lineageReport = i
            , lineageRelation = relation
            , lineageAncestors = ancestors (length (allReports reports)) relation
            , lineageAsReported = finalizedId <$> asReported
            , lineageDecisions = decisionsOf relation
            , lineageApprovedOn = approvedOn saved
            , lineageIssuances = issuances saved
            , lineageLines =
                [ LineComposition
                    (figureKey f)
                    (figureLabel f)
                    (if null asReported then Nothing else Map.lookup (figureKey f) reportedAmounts)
                    (figureAmount f)
                    (figureContributions f)
                    (figureEffects f)
                | f <- flatten (figuresOf saved)
                ]
            }
    where
        figuresOf = statementFigures . finalizedStatement
        flatten = concatMap (\f -> f : flatten (figureChildren f))
        -- 系譜は既存の版しか指せないので循環しないが、版の数で打ち切る。
        ancestors budget relation = case targetOf relation of
            Just t
                | budget > 0 ->
                    t : maybe [] (ancestors (budget - 1) . reportLineage . finalizedEdition) (findReport t reports)
            _ -> []


targetOf :: ReportLineage -> Maybe ReportId
targetOf = \case
    Original -> Nothing
    Replaces t _ -> Just t
    Restates t _ -> Just t
    RetrospectivelyApplies t _ _ -> Just t
    Reclassifies t _ -> Just t


amendedFrom :: ReportLineage -> Maybe ReportId
amendedFrom = \case
    Original -> Nothing
    Replaces _ _ -> Nothing
    relation -> targetOf relation


decisionsOf :: ReportLineage -> [DecisionId]
decisionsOf = \case
    Restates _ ds -> toList ds
    RetrospectivelyApplies _ _ ds -> toList ds
    _ -> []
