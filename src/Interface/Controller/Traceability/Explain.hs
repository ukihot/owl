{- | 説明系の照会（@owl trace@・@owl graph@・@owl explain@、設計書 6.13・11.2）。

帳簿を開き、Tx 履歴から説明系の読み取りモデル（'Query.Traceability'・'Query.Explanation'）を
構築して示す。業務規則は持たず、識別子の解決は Port（'resolveNodeRef'）に任せる。
-}
module Interface.Controller.Traceability.Explain
    ( runExplain
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
    ( resolveAccountAny
    , resolveNodeRef
    , resolveReport
    , resolveTxId
    )
import Domain.Book (TxHeader (..), bookReports)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Ref (EntityRef (..))
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Catalog.Traceability.Explain
import Interface.Cli (AsOfInput (..), ExplainTarget (..), TraceAction (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Traceability.Explain
import Query.Explanation
import Query.Traceability


runExplain :: Language -> KeyStore -> UUID -> FilePath -> TraceAction -> IO Outcome
runExplain lang keys peer root action =
    openBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [noBookText lang]) 4)
            | otherwise -> pure (answer lang book action)


answer :: Language -> OpenBook -> TraceAction -> Outcome
answer lang book action =
    case projectTrace (openedTxHistory book) of
        Left err -> failure 4 [presentTraceError lang state err]
        Right projection -> case action of
            TraceAction target direction ->
                withNode target \ref ->
                    treeOutcome
                        (traceHeadingText lang)
                        ( explore
                            (defaultGraphQuery ref) {graphDirection = direction}
                            projection
                        )
            GraphAction target depth limit direction asOfInput ->
                withNode target \ref ->
                    case asOfOf asOfInput of
                        Left errors -> requestFailure errors
                        Right asOf ->
                            treeOutcome
                                (graphHeadingText lang)
                                ( explore
                                    (defaultGraphQuery ref) {
                                        graphDirection = direction
                                        , graphDepth = depth
                                        , graphLimitPerNode = limit
                                        , graphAsOf = asOf
                                        }
                                    projection
                                )
            ExplainAction (ExplainEntity target) ->
                withNode target \ref ->
                    case ref of
                        EntityNode (RefDecision decision) ->
                            explanationOutcome $
                                presentDecisionExplanation lang state
                                    <$> explainDecision projection decision
                        EntityNode (RefLine line) ->
                            case explainItem projection line maxDay of
                                Right item -> success (presentItemExplanation lang state item)
                                Left _ ->
                                    explanationOutcome $
                                        presentEntityExplanation lang state
                                            <$> explainEntity projection ref
                        _ ->
                            explanationOutcome $
                                presentEntityExplanation lang state
                                    <$> explainEntity projection ref
            ExplainAction (ExplainBalance account asOf) ->
                case resolveAccountAny state account of
                    Left errors -> requestFailure errors
                    Right accountId ->
                        explanationOutcome $
                            presentBalanceExplanation lang state
                                <$> explainBalance projection accountId asOf
            ExplainAction (ExplainFigure report key) ->
                case resolveReport (bookReports state) report of
                    Left errors -> requestFailure errors
                    Right reportId ->
                        explanationOutcome $
                            presentFigureExplanation lang state
                                <$> explainFigure projection (FigureRef reportId key)
    where
        state = openedState book
        maxDay = fromGregorian 9999 12 31
        withNode target use = case resolveNodeRef state target of
            Left errors -> requestFailure errors
            Right ref -> use ref
        asOfOf = \case
            AsOfCurrent -> Right Current
            AsOfDayInput day -> Right (AccountingDay day)
            AsOfTxInput tx ->
                RecordedTx
                    <$> resolveTxId
                        (map txRefId (projectionTxOrderOf book))
                        tx
        treeOutcome heading = \case
            Left err -> failure (traceErrorCode err) [presentTraceError lang state err]
            Right tree -> success (presentTraceTree lang state heading tree)
        explanationOutcome = \case
            Left err -> failure (traceErrorCode err) [presentTraceError lang state err]
            Right shown -> success shown
        success shown = Outcome (Notice Succeeded shown) 0
        failure code shown = Outcome (Notice Failed shown) code
        requestFailure errors = failure 2 (map (presentRequestError lang) errors)


projectionTxOrderOf :: OpenBook -> [TxRef]
projectionTxOrderOf book =
    [ TxRef (txId header) (txRecordedAt header) (txActor header)
    | (header, _) <- openedTxHistory book
    ]


traceErrorCode :: TraceError -> Int
traceErrorCode = \case
    InvalidGraphQuery _ -> 2
    _ -> 1


presentRequestError :: Language -> RequestError -> Text
presentRequestError lang = \case
    UnknownReference reference -> unknownReferenceText lang reference
    AmbiguousReference reference candidates ->
        ambiguousReferenceText lang reference (T.unwords candidates)
    AmbiguousCounterpartyName reference candidates ->
        ambiguousReferenceText lang reference (T.unwords candidates)
    UnknownAccountCode reference -> unknownReferenceText lang reference
    UnknownSubaccountCode reference _ -> unknownReferenceText lang reference
    WrongReferenceKind reference -> malformedReferenceText lang reference
    MalformedReference reference -> malformedReferenceText lang reference
    TooShortReference reference -> malformedReferenceText lang reference
    other -> malformedReferenceText lang (T.show other)
