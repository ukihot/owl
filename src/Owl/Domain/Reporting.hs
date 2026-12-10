{-# LANGUAGE MultiWayIf #-}

-- | 確定報告と報告版のライフサイクル（設計書 6.12・6.17.7〜6.17.8）。報告の計算と修正版の数値は下位のモジュールにある。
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
    , figureAccount
    , figureEffects
    , ReportLine (..)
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
    , ReportEdition (..)
    , ReportLineage (..)
    , AmendContext (..)
    , amendReport
    , originalEdition
    , finalizedEdition
    , finalizeEdition
    , FinalizedReport
    , finalizedId
    , finalizedKind
    , finalizedStatement
    , finalizedSpec
    , finalizedDigest
    , IssueChannel (..)
    , Issuance (..)
    , approvedOn
    , issuances
    , approveReport
    , issueReport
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
import Data.Foldable (find, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Decision (DecisionId)
import Owl.Domain.Reporting.Amendment
import Owl.Domain.Reporting.Error
import Owl.Domain.Reporting.Statement
import Owl.Domain.Shared.DateRange (rangeEnd)
import Owl.Domain.Shared.Digest (ReportDigest, frameFields, sha256Text)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (Money (..))
import Owl.Domain.Shared.Reason (Reason, reasonToText)


data IssueChannel = Publication | Submission | Delivery
    deriving stock (Data, Eq, Generic, Show)


data Issuance = Issuance
    { issuedOn :: Day
    , channel :: IssueChannel
    , recipient :: Text
    , externalRef :: Maybe Text
    , issueNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data ReportLineage
    = Original
    | -- | 未交付の版の差し替え（RV4）。
      Replaces ReportId Reason
    | -- | 過年度誤謬の修正再表示（FR-RPT-023）。
      Restates ReportId (NonEmpty DecisionId)
    | -- | 会計方針の遡及適用（FR-RPT-024）。
      RetrospectivelyApplies ReportId PolicyRef (NonEmpty DecisionId)
    | -- | 表示方法の変更による組替え（FR-RPT-025）。
      Reclassifies ReportId Reason
    deriving stock (Data, Eq, Generic, Show)


data ReportEdition = ReportEdition
    { reportTitle :: Text
    , reportNotes :: [Text]
    , reportLineage :: ReportLineage
    }
    deriving stock (Data, Eq, Generic, Show)


originalEdition :: ReportKind -> ReportEdition
originalEdition kind = ReportEdition title [] Original
    where
        title = case kind of
            TrialBalance -> "試算表"
            BalanceSheet -> "貸借対照表"
            IncomeStatement -> "損益計算書"


finalizedEdition :: FinalizedReport -> ReportEdition
finalizedEdition = savedEdition


data FinalizedReport = FinalizedReport
    { savedId :: ReportId
    , savedSpec :: ReportSpec
    , savedStatement :: Statement
    , savedEdition :: ReportEdition
    , savedDigest :: ReportDigest
    , approvalDate :: Maybe Day
    , deliveries :: [Issuance]
    }
    deriving stock (Data, Eq, Generic, Show)


finalizedId :: FinalizedReport -> ReportId
finalizedId = savedId


finalizedKind :: FinalizedReport -> ReportKind
finalizedKind = reportKind . finalizedSpec


finalizedStatement :: FinalizedReport -> Statement
finalizedStatement = savedStatement


finalizedSpec :: FinalizedReport -> ReportSpec
finalizedSpec = savedSpec


finalizedDigest :: FinalizedReport -> ReportDigest
finalizedDigest = savedDigest


approvedOn :: FinalizedReport -> Maybe Day
approvedOn = approvalDate


issuances :: FinalizedReport -> [Issuance]
issuances = deliveries


newtype ReportState = ReportState (Map ReportId FinalizedReport)
    deriving stock (Data, Eq, Generic, Show)


emptyReports :: ReportState
emptyReports = ReportState Map.empty


findReport :: ReportId -> ReportState -> Maybe FinalizedReport
findReport i (ReportState reports) = Map.lookup i reports


allReports :: ReportState -> [FinalizedReport]
allReports (ReportState reports) = Map.elems reports


data ReportEvent
    = ReportFinalized FinalizedReport
    | ReportApproved ReportId Day
    | ReportIssued ReportId Issuance
    deriving stock (Data, Eq, Generic, Show)


data Finalization = NewReport ReportEvent | ExistingReport ReportId
    deriving stock (Data, Eq, Generic, Show)


data Reproduction = Reproduced | FiguresDiffer | CalculationVersionChanged
    deriving stock (Data, Eq, Generic, Show)


verifyReport :: ReportContext -> FinalizedReport -> Either ReportError Reproduction
verifyReport context finalized
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | specificationVersion spec /= currentSpecificationVersion = Right CalculationVersionChanged
    | Just _ <- amendedTarget (reportLineage (finalizedEdition finalized)) =
        Right (reproducedWhen (statementFigures (finalizedStatement finalized)))
    | otherwise = do
        statement <- report context spec
        pure (reproducedWhen (statementFigures statement))
    where
        spec = finalizedSpec finalized
        -- 修正した版は台帳から再計算できないので、凍結した数値と digest の整合だけを確かめる。
        reproducedWhen figures =
            if digestReport (finalizedEdition finalized) figures == finalizedDigest finalized
                then Reproduced
                else FiguresDiffer


finalize
    :: ReportContext -> ReportId -> ReportSpec -> ReportState -> Either ReportError Finalization
finalize context i spec = finalizeEdition context i spec (originalEdition (reportKind spec))


finalizeEdition
    :: ReportContext
    -> ReportId
    -> ReportSpec
    -> ReportEdition
    -> ReportState
    -> Either ReportError Finalization
finalizeEdition context i spec edition state@(ReportState reports)
    | reportBasis spec == IncludingDrafts = Left ReportContainsDrafts
    | reportAt spec /= snapshotTransaction context = Left ReportBasisMismatch
    | T.null (T.strip (reportTitle edition)) = Left EmptyReportTitle
    | Just _ <- amendedTarget (reportLineage edition) = Left LineageMismatch
    | Just existing <- find sameVersion reports =
        Right (ExistingReport (finalizedId existing))
    | Map.member i reports = Left (DuplicateReportId i)
    | otherwise = do
        case reportLineage edition of
            Replaces target _ -> case findReport target state of
                Nothing -> Left (ReportNotFound target)
                Just old
                    | not (null (issuances old)) -> Left (IssuedReportCannotBeReplaced target)
                    | replaced target state -> Left (ReportAlreadyReplaced target)
                    | otherwise -> pure ()
            _ -> pure ()
        NewReport . ReportFinalized . freeze <$> report context spec
    where
        sameVersion saved = finalizedSpec saved == spec && reportLineage (finalizedEdition saved) == reportLineage edition
        freeze statement =
            FinalizedReport
                i
                spec
                (statement {statementStatus = Final})
                edition
                (digestReport edition (statementFigures statement))
                Nothing
                []


applyEvent :: ReportState -> ReportEvent -> ReportState
applyEvent (ReportState reports) event = ReportState $ case event of
    ReportFinalized saved -> Map.insert (finalizedId saved) saved reports
    ReportApproved i date -> Map.adjust (\saved -> saved {approvalDate = Just date}) i reports
    ReportIssued i delivery -> Map.adjust (\saved -> saved {deliveries = deliveries saved <> [delivery]}) i reports


replaced :: ReportId -> ReportState -> Bool
replaced target = any pointsTo . allReports
    where
        pointsTo saved = case reportLineage (finalizedEdition saved) of
            Replaces i _ -> i == target
            _ -> False


approveReport :: ReportId -> Day -> ReportState -> Either ReportError ReportEvent
approveReport i date reports = case findReport i reports of
    Nothing -> Left (ReportNotFound i)
    Just saved
        | replaced i reports -> Left (ReportAlreadyReplaced i)
        | Just _ <- approvedOn saved -> Left (ReportAlreadyApproved i)
        | date < endOf (reportRange (finalizedSpec saved)) -> Left ApprovalBeforePeriodEnd
        | otherwise -> Right (ReportApproved i date)
    where
        endOf (AsOfDay end) = end
        endOf (During range) = rangeEnd range


issueReport :: ReportId -> Issuance -> ReportState -> Either ReportError ReportEvent
issueReport i delivery reports = do
    saved <- maybe (Left (ReportNotFound i)) Right (findReport i reports)
    date <- maybe (Left (ReportNotApproved i)) Right (approvedOn saved)
    if
        | replaced i reports -> Left (ReportAlreadyReplaced i)
        | issuedOn delivery < date -> Left IssueBeforeApproval
        | T.null (T.strip (recipient delivery)) -> Left EmptyIssueRecipient
        | otherwise -> Right (ReportIssued i delivery)


{- | 交付済みの版を修正した版を確定する（6.17.8、RV5・RV7）。数値は凍結した版から計算し、台帳を再計算しない。
仕様（基準 Tx を含む）は元の版のものを引き継ぎ、元の版は変えない。
-}
amendReport
    :: AmendContext -> ReportId -> ReportEdition -> ReportState -> Either ReportError Finalization
amendReport context i edition state@(ReportState reports) = do
    targetId <- maybe (Left LineageMismatch) Right (amendedTarget (reportLineage edition))
    target <- maybe (Left (ReportNotFound targetId)) Right (findReport targetId state)
    let
        spec = finalizedSpec target
        frozen = finalizedStatement target
        sameVersion saved = finalizedSpec saved == spec && reportLineage (finalizedEdition saved) == reportLineage edition
    if
        | T.null (T.strip (reportTitle edition)) -> Left EmptyReportTitle
        | null (issuances target) -> Left (AmendedReportNotIssued targetId)
        | Just existing <- find sameVersion reports -> Right (ExistingReport (finalizedId existing))
        | Map.member i reports -> Left (DuplicateReportId i)
        | otherwise -> do
            figures <- case reportLineage edition of
                Reclassifies _ _ -> reclassify (amendChart context) (reportKind spec) (statementFigures frozen)
                _ -> restate context spec (statementFigures frozen)
            pure
                ( NewReport
                    ( ReportFinalized
                        ( FinalizedReport
                            i
                            spec
                            frozen {statementFigures = figures}
                            edition
                            (digestReport edition figures)
                            Nothing
                            []
                        )
                    )
                )


amendedTarget :: ReportLineage -> Maybe ReportId
amendedTarget = \case
    Restates target _ -> Just target
    RetrospectivelyApplies target _ _ -> Just target
    Reclassifies target _ -> Just target
    Original -> Nothing
    Replaces _ _ -> Nothing


digestReport :: ReportEdition -> [Figure] -> ReportDigest
digestReport edition figures =
    sha256Text
        ( frameFields
            [reportTitle edition, frameFields (reportNotes edition), lineage, encodeList encodeFigure figures]
        )
    where
        lineage = case reportLineage edition of
            Original -> "original"
            Replaces (Id target) why -> frameFields ["replaces", UUID.toText target, reasonToText why]
            Restates (Id target) decisions -> frameFields ["restates", UUID.toText target, encodeDecisions decisions]
            RetrospectivelyApplies (Id target) policy decisions ->
                frameFields
                    ["retrospectively-applies", UUID.toText target, displayPolicyRef policy, encodeDecisions decisions]
            Reclassifies (Id target) why -> frameFields ["reclassifies", UUID.toText target, reasonToText why]
        encodeDecisions = encodeList encodeId . toList
        encodeId (Id x) = UUID.toText x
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
                <> if null (figureEffects figure) then mempty else encodeList encodeEffect (figureEffects figure)
        encodeEffect (Id decision, amount) = frameFields [UUID.toText decision, encodeMoney amount]
        encodeContribution (LineId (Id entry) number, amount) =
            frameFields [UUID.toText entry, T.show number, encodeMoney amount]
        encodeMoney (Money currency amount) = T.show currency <> ":" <> T.show amount
        encodeList encode values = frameFields (T.show (length values) : map encode values)
