-- | 試算表、貸借対照表、損益計算書と確定報告（設計書 6.12）。
module Owl.Domain.Reporting
    ( ReportId
    , ReportKind (..)
    , ReportRange (..)
    , ReportBasis (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , Figure
    , figureKey
    , figureAmount
    , figureChildren
    , figureContributions
    , figureDebit
    , figureCredit
    , figureLabel
    , Statement
    , statementStatus
    , statementFigures
    , statementSpec
    , statementPolicies
    , statementLimitations
    , statementCurrency
    , ReportContext (..)
    , currentSpecificationVersion
    , report
    , FinalizedReport
    , finalizedId
    , finalizedKind
    , finalizedStatement
    , finalizedSpec
    , finalizedDigest
    , ReportState
    , emptyReports
    , findReport
    , allReports
    , Finalization (..)
    , ReportEvent (..)
    , ReportError (..)
    , Reproduction (..)
    , verifyReport
    , finalize
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Book.Account (Account, AccountType (..), ChartState, Side (..))
import Owl.Domain.Ledger.Journal (LedgerState)
import Owl.Domain.Period.FiscalYear (FiscalYearState)
import Owl.Domain.Shared.ContentHash (ContentHash, frameFields, hashText)
import Owl.Domain.Shared.DateRange (DateRange, containsDay)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Currency (JPY), Money (..), toMoney)

import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Ledger.Journal qualified as Journal
import Owl.Domain.Period.FiscalYear qualified as Year


type ReportId = Id 'KReport


data ReportKind = TrialBalance | BalanceSheet | IncomeStatement
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReportRange = AsOfDay Day | During DateRange deriving stock (Data, Eq, Generic, Ord, Show)


data ReportBasis = PostedOnly | IncludingDrafts deriving stock (Data, Eq, Generic, Ord, Show)


data ReportSpec = ReportSpec
    { reportKind :: ReportKind
    , reportRange :: ReportRange
    , reportBasis :: ReportBasis
    , reportAt :: Id 'KTx
    , specificationVersion :: Integer
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReportStatus = Final | Provisional | IncludesDrafts deriving stock (Data, Eq, Generic, Show)


data Figure = Figure
    { figureKey :: Text
    , figureLabel :: Text
    , figureAmount :: Money
    , figureDebit :: Money
    , figureCredit :: Money
    , figureChildren :: [Figure]
    , figureContributions :: [(LineId, Money)]
    }
    deriving stock (Data, Eq, Generic, Show)


data Statement = Statement
    { statementStatus :: ReportStatus
    , statementFigures :: [Figure]
    , statementSpec :: ReportSpec
    , statementPolicies :: [PolicyRef]
    , statementLimitations :: [Text]
    , statementCurrency :: Currency
    }
    deriving stock (Data, Eq, Generic, Show)


data ReportContext = ReportContext
    { reportChart :: ChartState
    , reportLedger :: LedgerState
    , reportYears :: FiscalYearState
    , snapshotTransaction :: Id 'KTx
    , snapshotPolicies :: [PolicyRef]
    }


report :: ReportContext -> ReportSpec -> Either ReportError Statement
report context spec
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion =
        Left (UnsupportedReportVersion (specificationVersion spec))
    | not (null unknown) = Left (ReportUnknownAccounts unknown)
    | otherwise =
        (\figures -> Statement status figures spec (snapshotPolicies context) limitations JPY)
            <$> figuresFor
    where
        chart = reportChart context
        roots =
            sortOn
                Account.code
                [account | account <- Account.findAllAccounts chart, Account.parent account == Nothing]
        childrenByParent =
            Map.fromListWith
                (<>)
                [ (parent, [account])
                | account <- Account.findAllAccounts chart
                , Just parent <- [Account.parent account]
                ]
        status = case reportBasis spec of PostedOnly -> Provisional; IncludingDrafts -> IncludesDrafts
        entries =
            Journal.findPostedEntries (reportLedger context)
                <> [ entry
                   | reportBasis spec == IncludingDrafts
                   , entry <- Journal.findDraftEntries (reportLedger context)
                   ]
        rangeIncludes = case reportRange spec of
            AsOfDay end -> (<= end)
            During range -> containsDay range
        postings =
            [ ( Journal.lineAccount line
              ,
                  ( LineId (Journal.entryId entry) (Journal.lineNo line)
                  , Journal.lineSide line
                  , toMoney (Journal.lineAmount line)
                  , Journal.accountingDate entry
                  )
              )
            | entry <- entries
            , rangeIncludes (Journal.accountingDate entry)
            , line <- Journal.journalLines entry
            ]
        byAccount = Map.fromListWith (<>) [(i, [posting]) | (i, posting) <- postings]
        unknown = [i | i <- Map.keys byAccount, Account.findAccount i chart == Nothing]
        tree side account extra =
            aggregate
                (accountKey account)
                (Account.name account)
                side
                (Map.findWithDefault [] (Account.accountId account) byAccount)
                ( map
                    (\child -> tree side child [])
                    (sortOn Account.code (Map.findWithDefault [] (Account.accountId account) childrenByParent))
                    <> extra
                )
        figuresFor = case (reportKind spec, reportRange spec) of
            (TrialBalance, _) -> Right [tree Debit root [] | root <- roots]
            (IncomeStatement, During _) ->
                Right
                    ( [ tree (elementSide (Account.accountType root)) root []
                      | root <- roots
                      , Account.accountType root `elem` [Income, Expense]
                      ]
                        <> [aggregate "net-profit" "当期純損益" Credit (profitPostings (const True)) []]
                    )
            (BalanceSheet, AsOfDay end) -> case find
                (\year -> Year.yearStart year <= end && end <= Year.yearEnd year)
                (Year.fiscalYears (reportYears context)) of
                Nothing -> Left InvalidReportRange
                Just year ->
                    Right
                        [ tree
                            (elementSide kind)
                            root
                            [ figure
                            | kind == Equity
                            , figure <-
                                [ aggregate "retained-earnings" "繰越利益（導出）" Credit (profitPostings (< Year.yearStart year)) []
                                , aggregate "current-profit" "当期純損益" Credit (profitPostings (>= Year.yearStart year)) []
                                ]
                            ]
                        | root <- roots
                        , let
                            kind = Account.accountType root
                        , kind `elem` [Asset, Liability, Equity]
                        ]
            _ -> Left InvalidReportRange
        profitPostings within =
            [ posting
            | (i, posting@(_, _, _, date)) <- postings
            , within date
            , Just account <- [Account.findAccount i chart]
            , Account.accountType account `elem` [Income, Expense]
            ]
        accountKey :: Account -> Text
        accountKey account = "account:" <> Account.code account


currentSpecificationVersion :: Integer
currentSpecificationVersion = 1


elementSide :: AccountType -> Side
elementSide = \case Asset -> Debit; Expense -> Debit; _ -> Credit


aggregate :: Text -> Text -> Side -> [(LineId, Side, Money, Day)] -> [Figure] -> Figure
aggregate key label side postings children =
    Figure
        key
        label
        (Money JPY (sum (map (minor . snd) contributions)))
        (Money JPY (total Debit + sum (map (minor . figureDebit) children)))
        (Money JPY (total Credit + sum (map (minor . figureCredit) children)))
        children
        contributions
    where
        total direction = sum [minor value | (_, postingSide, value, _) <- postings, postingSide == direction]
        contributions =
            sort
                ( [ (line, value {minor = if side == postingSide then minor value else negate (minor value)})
                  | (line, postingSide, value, _) <- postings
                  ]
                    <> concatMap figureContributions children
                )


limitations :: [Text]
limitations =
    [ "IFRS を参照した処理であり、IFRS 準拠の財務諸表ではありません。"
    , "キャッシュ・フロー計算書、資本変動計算書および税務処理は対象外です。"
    , "減損、再評価、構成部分別償却および定額法以外の償却は未対応です。"
    ]


data FinalizedReport = FinalizedReport ReportId ReportSpec Statement ContentHash
    deriving stock (Data, Eq, Generic, Show)


finalizedId :: FinalizedReport -> ReportId
finalizedId (FinalizedReport i _ _ _) = i


finalizedKind :: FinalizedReport -> ReportKind
finalizedKind (FinalizedReport _ spec _ _) = reportKind spec


finalizedStatement :: FinalizedReport -> Statement
finalizedStatement (FinalizedReport _ _ statement _) = statement


finalizedSpec :: FinalizedReport -> ReportSpec
finalizedSpec (FinalizedReport _ spec _ _) = spec


finalizedDigest :: FinalizedReport -> ContentHash
finalizedDigest (FinalizedReport _ _ _ digest) = digest


newtype ReportState = ReportState (Map ReportId FinalizedReport)
    deriving stock (Data, Eq, Generic, Show)


emptyReports :: ReportState
emptyReports = ReportState Map.empty


findReport :: ReportId -> ReportState -> Maybe FinalizedReport
findReport i (ReportState reports) = Map.lookup i reports


allReports :: ReportState -> [FinalizedReport]
allReports (ReportState reports) = Map.elems reports


newtype ReportEvent = ReportFinalized FinalizedReport deriving stock (Data, Eq, Generic, Show)


data Finalization = NewReport ReportEvent | ExistingReport ReportId
    deriving stock (Data, Eq, Generic, Show)


data ReportError
    = InvalidReportRange
    | ReportBasisMismatch
    | ReportContainsDrafts
    | UnsupportedReportVersion Integer
    | DuplicateReportId ReportId
    | ReportUnknownAccounts [Account.AccountId]
    deriving stock (Data, Eq, Generic, Show)


data Reproduction = Reproduced | FiguresDiffer | CalculationVersionChanged
    deriving stock (Data, Eq, Generic, Show)


verifyReport :: ReportContext -> FinalizedReport -> Either ReportError Reproduction
verifyReport context finalized
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion = Right CalculationVersionChanged
    | otherwise = do
        statement <- report context spec
        pure
            ( if digestFigures (statementFigures statement) == finalizedDigest finalized
                then Reproduced
                else FiguresDiffer
            )
    where
        spec = finalizedSpec finalized


finalize
    :: ReportContext -> ReportId -> ReportSpec -> ReportState -> Either ReportError Finalization
finalize context i spec (ReportState reports)
    | reportBasis spec == IncludingDrafts = Left ReportContainsDrafts
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | Just existing <- find ((== spec) . finalizedSpec) reports =
        Right (ExistingReport (finalizedId existing))
    | Map.member i reports = Left (DuplicateReportId i)
    | otherwise = NewReport . ReportFinalized . freeze <$> report context spec
    where
        freeze statement =
            FinalizedReport
                i
                spec
                (statement {statementStatus = Final})
                (digestFigures (statementFigures statement))


applyEvent :: ReportState -> ReportEvent -> ReportState
applyEvent (ReportState reports) (ReportFinalized finalized) =
    ReportState (Map.insert (finalizedId finalized) finalized reports)


digestFigures :: [Figure] -> ContentHash
digestFigures = hashText . encodeList encodeFigure
    where
        encodeFigure figure =
            frameFields
                [ figureKey figure
                , figureLabel figure
                , encodeMoney (figureAmount figure)
                , encodeMoney (figureDebit figure)
                , encodeMoney (figureCredit figure)
                ]
                <> encodeList encodeContribution (figureContributions figure)
                <> encodeList encodeFigure (figureChildren figure)
        encodeContribution (LineId (Id entry) number, amount) =
            frameFields [UUID.toText entry, T.pack (show number), encodeMoney amount]
        encodeMoney (Money currency amount) = T.pack (show currency <> ":" <> show amount)
        encodeList encode values = frameFields (T.pack (show (length values)) : map encode values)
