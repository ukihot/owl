{- | 説明系読み取りモデル：会計グラフ・由来・不足の明示（設計書 6.13、FR-TRC-*・FR-GRP-*）。

答えだけでなく根拠（関係の意味・金額・適用日・理由・記録 Tx・終了 Tx）を検証し、
辿れない部分が不足として明示されること、過去時点の関係を現在と混同しないことを検証する。
-}
module Query.TraceabilitySpec (spec) where

import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Time.Calendar (fromGregorian)
import Data.UUID.Types (fromWords)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Clearing.RecordClearing
    ( AllocationRequest (..)
    , ClearingRequest (..)
    , responseClearing
    )
import Application.Port.Resolve.Reference (resolveEntry)
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book (TxHeader (..), applyEvent, bookLedger, emptyBookState)
import Domain.Clearing (AllocationInput (..), ClearingInput (..), createClearing)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryId
    , EntryKind (..)
    , JournalEvent (..)
    , LineId (..)
    , Origin (..)
    , createDraftEntry
    )
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability
import Support.AppFixtures (createRequest, payment, purchase)
import Support.History (History (..), commit, recording, richHistory)

import Domain.Clearing qualified as Clearing


-- | 購入（未払金 100,000）→ 一部支払（60,000）→ 消込（60,000）の履歴。
scenario :: IO (History, EntryId, EntryId)
scenario = do
    boughtRef <- newRef
    paidRef <- newRef
    history <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        bought <- commit r "purchase" \e s -> recordTransaction e s purchase
        paid <- commit r "payment" \e s -> recordTransaction e s payment
        writeRef boughtRef (responseEntry bought)
        writeRef paidRef (responseEntry paid)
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
    boughtText <- readRef boughtRef
    paidText <- readRef paidRef
    case ( resolveEntry (bookLedger (historyState history)) boughtText
         , resolveEntry (bookLedger (historyState history)) paidText
         ) of
        (Right bought, Right paid) -> pure (history, bought, paid)
        _ -> fail "scenario entries do not resolve"
    where
        newRef = do
            ref <- newIORef ""
            pure ref
        writeRef = writeIORef
        readRef = readIORef


projectionOf :: History -> IO TraceProjection
projectionOf history =
    case projectTrace [(header, toList events) | (header, events) <- historyTxs history] of
        Right projection -> pure projection
        Left err -> fail ("projection failed: " <> show err)


treeNodes :: TraceTree -> [NodeRef]
treeNodes = \case
    TraceNode summary children -> summaryRef summary : concatMap (treeNodes . snd) children
    SeenAbove ref -> [ref]
    Truncated _ -> []


seenAbove :: TraceTree -> [NodeRef]
seenAbove = \case
    TraceNode _ children -> concatMap (seenAbove . snd) children
    SeenAbove ref -> [ref]
    Truncated _ -> []


truncated :: TraceTree -> [Int]
truncated = \case
    TraceNode _ children -> concatMap (truncated . snd) children
    SeenAbove _ -> []
    Truncated n -> [n]


spec :: Spec
spec = do
    describe "FR-TRC-002 FR-TRC-003 関係の導出：意味・金額・適用日・記録 Tx を持つ" $ do
        it "derives DerivedFrom, Recognizes, AppliesPolicy, Allocates and Clears with amounts" $ do
            (history, bought, paid) <- scenario
            projection <- projectionOf history
            let
                edges = projectionEdges projection
                relations = Set.fromList (map edgeRelation edges)
            relations
                `shouldSatisfy` \rs ->
                    all
                        (`Set.member` rs)
                        [DerivedFrom, Recognizes, AppliesPolicy, Allocates, Clears, BelongsTo, PostsTo]
            let
                allocates = [e | e <- edges, edgeRelation e == Allocates]
            map edgeAmount allocates `shouldBe` [Just (Money JPY 60000)]
            map edgeEffectiveOn allocates `shouldBe` [Just (fromGregorian 2027 2 28)]
            map edgeFrom allocates `shouldBe` [EntityNode (RefLine (LineId paid 1))]
            map edgeTo allocates `shouldBe` [EntityNode (RefLine (LineId bought 2))]
            -- 記録 Tx が付く（FR-TRC-005・FR-TRC-010）。消込の Tx は最後の Tx
            map (fmap txRefId . edgeRecordedIn) allocates
                `shouldBe` [Just (txId (fst (last (historyTxs history))))]
            all (isJust . edgeRecordedIn) edges `shouldBe` True

        it "every node summary carries its kind, status and recording Tx" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            summary <- maybe (fail "no summary") pure (nodeSummary projection (EntityNode (RefJournal bought)))
            summaryKind summary `shouldBe` JournalNode
            summaryStatus summary `shouldBe` NodePosted
            summaryAmount summary `shouldBe` Just (Money JPY 100000)
            summaryDate summary `shouldBe` Just (fromGregorian 2027 2 10)
            summaryRecordedIn summary `shouldSatisfy` isJust

    describe "FR-GRP-003 FR-GRP-004 起点と探索方向" $ do
        it "upstream from a journal reaches its decision, fact and policy" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDirection = Upstream}
                        projection
            let
                kinds = map summaryKind [s | TraceNode s _ <- flatten tree]
            kinds `shouldSatisfy` \ks -> all (`elem` ks) [DecisionNode, FactNode, PolicyNode]

        it "downstream from a fact reaches the journal and the clearing" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            factRef <- case [edgeTo e | e <- projectionEdges projection, edgeRelation e == Recognizes] of
                ref : _ -> pure ref
                [] -> fail "no Recognizes edge"
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery factRef) {graphDirection = Downstream, graphDepth = 6} projection
            treeNodes tree `shouldSatisfy` elem (EntityNode (RefJournal bought))
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` elem ClearingNode

        it "evidence reaches accounting downstream (FR-TRC-024) in the rich history" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                evidenced = [e | e <- projectionEdges projection, edgeRelation e == EvidencedBy]
            evidenced `shouldSatisfy` (not . null)
            -- 関連付けの解除は理由と終了 Tx を残す（FR-TRC-005）
            [e | e <- evidenced, not (isActiveEdge e)]
                `shouldSatisfy` all (\e -> isJust (edgeEndedReason e) && isJust (edgeEndedIn e))

    describe "FR-GRP-007 FR-GRP-009 多対多と省略の明示" $ do
        it "a node reached by two paths is shown once and then as SeenAbove (AC-029)" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = 4} projection
            seenAbove tree `shouldSatisfy` (not . null)

        it "relations beyond the per-node limit are truncated with their count" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {graphLimitPerNode = 1}
                        projection
            truncated tree `shouldSatisfy` any (> 0)

        it "depth zero returns only the root" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = 0} projection
            treeNodes tree `shouldBe` [EntityNode (RefJournal bought)]

    describe "FR-GRP-008 探索範囲の指定" $ do
        it "filters by relation kind" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphRelations = Just (Set.singleton BelongsTo)
                            }
                        projection
            map edgeRelation (concatMap (map fst . childrenOf) (flatten tree))
                `shouldSatisfy` all (== BelongsTo)

        it "filters by entity kind" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {
                            graphEntityKinds = Just (Set.singleton DecisionNode)
                            , graphDirection = Upstream
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree]
                `shouldSatisfy` all (`elem` [JournalNode, DecisionNode])

    describe "FR-GRP-010 過去時点の関係" $ do
        it "a clearing recorded later is not shown at an earlier Tx" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            let
                purchaseTx = txId (fst (historyTxs history !! 1))
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphDepth = 4
                            , graphAsOf = RecordedTx purchaseTx
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` notElem ClearingNode

        it "a clearing applied later is not shown as of an earlier accounting day" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphDepth = 4
                            , graphAsOf = AccountingDay (fromGregorian 2027 2 27)
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` notElem ClearingNode

    describe "FR-TRC-025 由来と不足の明示（AC-030）" $ do
        it "provenance walks journal, decision and fact, and names the missing evidence" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            let
                result = provenance projection (EntityNode (RefJournal bought))
            map nodeKindOf (provenancePath result) `shouldBe` [JournalNode, DecisionNode, FactNode]
            provenanceGaps result `shouldSatisfy` elem EvidenceMissing

        it "a projection from state alone names the unknown recording Tx as a gap" $ do
            (history, bought, _) <- scenario
            let
                projection = projectTraceState (historyState history)
                result = provenance projection (EntityNode (RefJournal bought))
            provenanceGaps result `shouldSatisfy` elem TxUnknown
            all (isJust . edgeRecordedIn) (projectionEdges projection) `shouldBe` False

    describe "FR-TRC-006 FR-TRC-007 参照の完全性と循環の検出" $ do
        it "reports a dangling reference instead of hiding it" $ do
            let
                unknownDecision = Id (fromWords 0 0 0 4242)
                entryId' = Id (fromWords 0 0 0 4243)
                Right draft =
                    createDraftEntry
                        entryId'
                        DraftInput {
                            diKind = Regular
                            , diDate = fromGregorian 2027 2 10
                            , diDescription = "dangling"
                            , diLines = []
                            , diOrigin = FromDecisions (unknownDecision :| [])
                            , diPostingKey = Nothing
                            , diReversal = Nothing
                            }
                state = applyEvent emptyBookState (JournalEvent (JournalDrafted draft))
                projection = projectTraceState state
            traceProblems projection
                `shouldSatisfy` any \case
                    DanglingReference _ -> True
                    _ -> False
            summary <-
                maybe (fail "no summary") pure (nodeSummary projection (EntityNode (RefDecision unknownDecision)))
            summaryStatus summary `shouldBe` NodeMissing
            summaryGaps summary
                `shouldSatisfy` elem (DanglingReferenceGap (EntityNode (RefDecision unknownDecision)))

        it "reports a cycle in Allocates" $ do
            let
                lineA = LineId (Id (fromWords 0 0 0 11)) 1
                lineB = LineId (Id (fromWords 0 0 0 12)) 1
                Right amount = mkPositive (Money JPY 100)
                Right clearing =
                    createClearing
                        (Id (fromWords 0 0 0 13))
                        Nothing
                        ClearingInput {
                            ciAccount = Id (fromWords 0 0 0 14)
                            , ciAppliedOn = fromGregorian 2027 2 28
                            , ciAllocations =
                                [ AllocationInput lineA lineB amount
                                , AllocationInput lineB lineA amount
                                ]
                            , ciMemo = Nothing
                            }
                state = applyEvent emptyBookState (ClearingEvent (Clearing.ClearingRecorded clearing))
            traceProblems (projectTraceState state)
                `shouldSatisfy` any \case
                    CyclicRelation Allocates _ -> True
                    _ -> False

        it "the rich history has no self-reference or forbidden cycle" $ do
            history <- richHistory
            projection <- projectionOf history
            traceProblems projection
                `shouldSatisfy` all \case
                    DanglingReference _ -> True
                    _ -> False

    describe "異常系：問い合わせと履歴の検証" $ do
        it "rejects an unknown root" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            explore (defaultGraphQuery (EntityNode (RefJournal (Id (fromWords 9 9 9 9))))) projection
                `shouldSatisfy` \case
                    Left (UnknownNode _) -> True
                    _ -> False

        it "rejects a negative depth and a non-positive limit" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = -1} projection
                `shouldSatisfy` \case
                    Left (InvalidGraphQuery _) -> True
                    _ -> False
            explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphLimitPerNode = 0} projection
                `shouldSatisfy` \case
                    Left (InvalidGraphQuery _) -> True
                    _ -> False

        it "rejects a history with a duplicated Tx" $ do
            (history, _, _) <- scenario
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
            projectTrace (txs <> take 1 txs)
                `shouldSatisfy` \case
                    Left (InvalidHistory _) -> True
                    _ -> False

        it "rejects a history whose parent Tx is missing" $ do
            (history, _, _) <- scenario
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
            projectTrace (drop 1 txs)
                `shouldSatisfy` \case
                    Left (InvalidHistory _) -> True
                    _ -> False

        it "an empty history projects to an empty graph" $ do
            projection <- either (fail . show) pure (projectTrace [])
            projectionEdges projection `shouldBe` []
            Map.null (projectionNodes projection) `shouldBe` True

    describe "取消・訂正の理由が関係に残る（FR-TRC-005）" $ do
        it "reversal and correction edges in the rich history carry their reasons" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                reasons =
                    [ reason
                    | e <- projectionEdges projection
                    , edgeRelation e `elem` [Reverses, Corrects, Supersedes]
                    , Just reason <- [edgeReason e]
                    ]
            reasons `shouldSatisfy` (not . null)
            -- 取消された消込の Allocates は終了理由を持つ
            [e | e <- projectionEdges projection, edgeRelation e == Allocates, not (isActiveEdge e)]
                `shouldSatisfy` all (isJust . edgeEndedReason)


flatten :: TraceTree -> [TraceTree]
flatten tree@(TraceNode _ children) = tree : concatMap (flatten . snd) children
flatten tree = [tree]


childrenOf :: TraceTree -> [(Edge, TraceTree)]
childrenOf (TraceNode _ children) = children
childrenOf _ = []
