-- | 後発事象の日付の関係（設計書 6.17.9, FR-RPT-027）。分類は判断せず、日付の関係だけを示す。
module Owl.Query.SubsequentEventView
    ( SubsequentEvent (..)
    , SubsequentEventView (..)
    , SubsequentEventError (..)
    , subsequentEvents
    )
where

import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NonEmpty

import Owl.Domain.Book (BookState, bookFacts, bookReports)
import Owl.Domain.Fact (FactId, KnownOn (..))
import Owl.Domain.Reporting (ReportId)
import Owl.Domain.Shared.DateRange (rangeEnd)

import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Reporting qualified as Report


data SubsequentEvent
    = -- | 決算日の後に発生した事実（発生日）
      OccurredAfter FactId Day
    | -- | 決算日の後に知った事実（知った日と、それが申告か既定値か）
      KnownAfter FactId KnownOn
    deriving stock (Eq, Show)


data SubsequentEventView = SubsequentEventView
    { balanceSheetDate :: Day
    , approvedOn :: Maybe Day
    -- ^ 未承認なら上限を設けない
    , subsequent :: [SubsequentEvent]
    }
    deriving stock (Eq, Show)


data SubsequentEventError = ReportNotFound ReportId | NotABalanceSheet ReportId
    deriving stock (Eq, Show)


subsequentEvents :: ReportId -> BookState -> Either SubsequentEventError SubsequentEventView
subsequentEvents i state = do
    report <- maybe (Left (ReportNotFound i)) Right (Report.findReport i (bookReports state))
    if Report.finalizedKind report /= Report.BalanceSheet then Left (NotABalanceSheet i) else Right ()
    let
        closing = case Report.reportRange (Report.finalizedSpec report) of
            Report.AsOfDay day -> day
            Report.During range -> rangeEnd range
        approval = Report.approvedOn report
        within day = day > closing && maybe True (day <=) approval
    pure
        SubsequentEventView
            { balanceSheetDate = closing
            , approvedOn = approval
            , subsequent =
                concat
                    [ [OccurredAfter (Fact.factId fact) occurred | within occurred]
                        <> [KnownAfter (Fact.factId fact) known | within (knownDay known)]
                    | fact <- Fact.allFacts (bookFacts state)
                    , let
                        occurred = Fact.occurredOn (Fact.dates (Fact.revisionContent (Fact.currentRevision fact)))
                        known = Fact.revisionKnownOn (NonEmpty.head (Fact.factRevisions fact))
                    ]
            }
    where
        knownDay = \case
            Declared day -> day
            DefaultedToRecordedDay day -> day
