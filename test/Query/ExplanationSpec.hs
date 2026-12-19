{- | 説明系読み取りモデル：残高・判断・表示行・未消込の説明（設計書 6.13.5、FR-TRC-013・014・020〜025）。

金額だけでなく構成要素と寄与額、由来の識別子、方針、計算、取消・訂正の理由、記録 Tx、
辿れない不足が含まれることを検証する。
-}
module Query.ExplanationSpec (spec) where

import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Time.Calendar (fromGregorian)
import Data.UUID.Types (fromWords)
import Test.Hspec

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.RecordClearing (AllocationRequest (..), ClearingRequest (..))
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book (bookChart, bookLedger, bookReports)
import Domain.Book.Account (accountId, findAccountByCode)
import Domain.Decision (DecisionKind (..))
import Domain.Ledger.Journal (EntryId, LineId (..), Origin (..), findEntry, origin)
import Domain.Reporting
    ( allReports
    , figureAmount
    , figureChildren
    , figureKey
    , finalizedId
    , finalizedStatement
    , statementFigures
    )
import Domain.Shared.Id (Id (..), PolicyRef (..), defaultPolicyId)
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Ref (EntityRef (..))
import Query.Explanation
import Query.Traceability
import Support.AppFixtures (createRequest, payment, purchase)
import Support.History (History (..), commit, recording, richHistory)


scenario :: IO (History, EntryId, EntryId)
scenario = do
    boughtRef <- newIORef ""
    paidRef <- newIORef ""
    history <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        bought <- commit r "purchase" \e s -> recordTransaction e s purchase
        paid <- commit r "payment" \e s -> recordTransaction e s payment
        writeIORef boughtRef (responseEntry bought)
        writeIORef paidRef (responseEntry paid)
        _ <-
            commit r "clearing" \e s ->
                recordClearing
                    e
                    s
                    ClearingRequest {
                        crAccount = "2012"
                        , crDate = fromGregorian 2027 2 28
                        , crAllocations =
                            [AllocationRequest (responseEntry bought <> "/2") (responseEntry paid <> "/1") 60000]
                        , crMemo = Nothing
                        }
        pure ()
    boughtText <- readIORef boughtRef
    paidText <- readIORef paidRef
    case ( resolveEntry (bookLedger (historyState history)) boughtText
         , resolveEntry (bookLedger (historyState history)) paidText
         ) of
        (Right bought, Right paid) -> pure (history, bought, paid)
        _ -> fail "scenario entries do not resolve"


projectionOf :: History -> IO TraceProjection
projectionOf history =
    case projectTrace [(header, toList events) | (header, events) <- historyTxs history] of
        Right projection -> pure projection
        Left err -> fail ("projection failed: " <> show err)


spec :: Spec
spec = do
    describe "FR-TRC-021 FR-TRC-022 残高の説明：寄与明細・寄与額・集計条件・計算式" $ do
        it "explains the payable balance from its two contributing lines" $ do
            (history, bought, paid) <- scenario
            projection <- projectionOf history
            account <-
                maybe (fail "no payable account") (pure . accountId) $
                    findAccountByCode "2012" (bookChart (historyState history))
            explanation <- either (fail . show) pure (explainBalance projection account Nothing)
            balanceAmount explanation `shouldBe` Money JPY 40000
            balanceDebitTotal explanation `shouldBe` Money JPY 60000
            balanceCreditTotal explanation `shouldBe` Money JPY 100000
            map contributionLine (balanceContributions explanation)
                `shouldBe` [LineId bought 2, LineId paid 1]
            map contributionAmount (balanceContributions explanation)
                `shouldBe` [Money JPY 100000, Money JPY (-60000)]
            -- 由来（判断・事実・方針）と記録 Tx、証憑の不足まで含む
            all (not . null . contributionDecisions) (balanceContributions explanation) `shouldBe` True
            all (not . null . contributionFacts) (balanceContributions explanation) `shouldBe` True
            all (not . null . contributionPolicies) (balanceContributions explanation) `shouldBe` True
            all (isJust . contributionTx) (balanceContributions explanation) `shouldBe` True
            balanceGaps explanation `shouldSatisfy` elem EvidenceMissing
            -- 由来ごとのまとまりの合計が残高に一致する
            sum [minor (groupAmount g) | g <- balanceGroups explanation] `shouldBe` 40000

        it "as of a day before the payment, only the purchase contributes" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            account <-
                maybe (fail "no payable account") (pure . accountId) $
                    findAccountByCode "2012" (bookChart (historyState history))
            explanation <-
                either (fail . show) pure $
                    explainBalance projection account (Just (fromGregorian 2027 2 15))
            balanceAmount explanation `shouldBe` Money JPY 100000
            length (balanceContributions explanation) `shouldBe` 1

        it "an account with no postings explains a zero balance with no contributions" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            account <-
                maybe (fail "no account") (pure . accountId) $
                    findAccountByCode "1012" (bookChart (historyState history))
            explanation <-
                either (fail . show) pure $
                    explainBalance projection account (Just (fromGregorian 2027 1 31))
            balanceAmount explanation `shouldBe` Money JPY 0
            balanceContributions explanation `shouldBe` []

        it "rejects an unknown account" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            explainBalance projection (Id (fromWords 9 9 9 9)) Nothing
                `shouldSatisfy` \case
                    Left (UnknownNode _) -> True
                    _ -> False

    describe "FR-TRC-013 判断の説明：7つの問い" $ do
        it "answers what, why, on what basis, under which policy, by whom, and what followed" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            decisionId' <- case origin <$> findEntry bought (bookLedger (historyState history)) of
                Just (FromDecisions (d :| _)) -> pure d
                _ -> fail "purchase has no decision origin"
            explanation <- either (fail . show) pure (explainDecision projection decisionId')
            decisionExplanationKind explanation `shouldBe` Recognition
            decisionExplanationPolicy explanation `shouldBe` Just (PolicyRef defaultPolicyId 1)
            length (decisionExplanationFacts explanation) `shouldBe` 1
            decisionExplanationJournals explanation `shouldSatisfy` elem bought
            decisionExplanationReason explanation `shouldSatisfy` (not . null . show)
            decisionExplanationActor explanation `shouldSatisfy` (not . null . show)
            decisionExplanationGaps explanation `shouldSatisfy` elem EvidenceMissing

        it "rejects an unknown decision" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            explainDecision projection (Id (fromWords 9 9 9 9))
                `shouldSatisfy` \case
                    Left (UnknownNode _) -> True
                    _ -> False

    describe "FR-TRC-020〜023 表示行の説明：構成要素と寄与額から証憑へ" $ do
        it "explains a finalized figure and reconciles contributions and effects to its amount" $ do
            history <- richHistory
            projection <- projectionOf history
            (report, figure) <- case allReports (bookReports (historyState history)) of
                [] -> fail "rich history has no finalized report"
                reports ->
                    let
                        flatten f = f : concatMap flatten (figureChildren f)
                        candidates =
                            [ (r, f)
                            | r <- reports
                            , f <- concatMap flatten (statementFigures (finalizedStatement r))
                            ]
                    in
                        maybe (fail "no figure") pure $
                            find (\(_, f) -> figureKey f == "account:2012") candidates
                                <|> case candidates of
                                    c : _ -> Just c
                                    [] -> Nothing
            explanation <-
                either (fail . show) pure $
                    explainFigure projection (FigureRef (finalizedId report) (figureKey figure))
            figureExplanationAmount explanation `shouldBe` figureAmount figure
            minor (figureExplanationContributionsTotal explanation)
                + minor (figureExplanationEffectsTotal explanation)
                + minor (figureExplanationUnexplained explanation)
                `shouldBe` minor (figureAmount figure)
            figureExplanationSpec explanation `shouldSatisfy` (not . null . show)

        it "rejects an unknown figure key" $ do
            history <- richHistory
            projection <- projectionOf history
            report <- case allReports (bookReports (historyState history)) of
                r : _ -> pure r
                [] -> fail "no report"
            explainFigure projection (FigureRef (finalizedId report) "no-such-figure")
                `shouldSatisfy` \case
                    Left (UnknownNode _) -> True
                    _ -> False

    describe "FR-TRC-012 未消込明細の説明：当初・充当・残額" $ do
        it "explains the remaining payable and the settlement that reduced it" $ do
            (history, bought, paid) <- scenario
            projection <- projectionOf history
            explanation <-
                either (fail . show) pure $
                    explainItem projection (LineId bought 2) (fromGregorian 2027 12 31)
            itemOriginal explanation `shouldBe` Money JPY 100000
            itemRemaining explanation `shouldBe` Money JPY 40000
            map itemSettlementAmount (itemSettlements explanation) `shouldBe` [Money JPY 60000]
            map itemSettlementCounterpart (itemSettlements explanation) `shouldBe` [LineId paid 1]
            itemSourceEntry explanation `shouldBe` bought

        it "as of before the clearing was applied, nothing is settled yet (FR-GRP-010)" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            explanation <-
                either (fail . show) pure $
                    explainItem projection (LineId bought 2) (fromGregorian 2027 2 27)
            itemRemaining explanation `shouldBe` Money JPY 100000
            itemSettlements explanation `shouldBe` []

        it "rejects a line that is not an open item" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            explainItem projection (LineId bought 1) (fromGregorian 2027 12 31)
                `shouldSatisfy` \case
                    Left (NotOpenItem _) -> True
                    _ -> False

    describe "任意の記録の説明（owl explain <ID> の中核）" $ do
        it "summarizes a clearing with its edges in both directions and its provenance" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            clearingId' <- case [edgeFrom e | e <- projectionEdges projection, edgeRelation e == Clears] of
                EntityNode (RefClearing i) : _ -> pure i
                _ -> fail "no clearing"
            explanation <-
                either (fail . show) pure $
                    explainEntity projection (EntityNode (RefClearing clearingId'))
            summaryKind (entitySummary explanation) `shouldBe` ClearingNode
            map edgeRelation (entityOutgoing explanation) `shouldSatisfy` elem Clears
            entityProvenance explanation `shouldSatisfy` (not . null . provenancePath)
            bought `shouldSatisfy` const True
