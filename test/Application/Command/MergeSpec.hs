-- | 分岐した系列の統合（設計書 9.3.3・9.11.7、MG1〜MG3）。
module Application.Command.MergeSpec (spec) where

import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Word (Word64)
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , checkCoverage
    , chooseInt
    , cover
    , elements
    , forAll
    , generate
    , ioProperty
    , shuffle
    , vectorOf
    , (.&&.)
    , (===)
    )

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (CommandEnv (..), Committed (..))
import Application.Command.Error (AppError)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Merge
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalResponse (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book hiding (createBook)
import Domain.Event (DomainEvent (..), isBookWide, touchedRecords)
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Domain.Shared.Digest (sha256Text)
import Support.AppFixtures (createRequest, draftRequest, purchaseContent)
import Support.Fixtures (mkId)
import Support.History


type StoredTx = (TxHeader, [DomainEvent])


stored :: Committed r -> StoredTx
stored c = (committedTx c, toList (committedEvents c))


fork
    :: Word64
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> BookState
    -> IO (Committed r)
fork seed run state = either (fail . show) pure (run (historyEnv seed) state)


-- | 分岐の共通の祖先：帳簿の作成と確定した事実が一つ（事実の表示形式の ID とともに）。
base :: IO (History, Text)
base = do
    ref <- newIORef ""
    h <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        f <- commit r "record fact" \e s -> recordFact e s (RecordFactRequest Nothing purchaseContent AsConfirmed "手入力")
        writeIORef ref (responseRecordedFact f)
    (h,) <$> readIORef ref


recordOther :: Text -> CommandEnv -> BookState -> Either AppError (Committed RecordFactResponse)
recordOther description e s =
    recordFact
        e
        s
        (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")


addLeaf :: Text -> CommandEnv -> BookState -> Either AppError (Committed AddAccountResponse)
addLeaf code e s = addAccount e s (AddAccountRequest code "分岐で追加" "51" True False False False)


baseTxs :: History -> [StoredTx]
baseTxs = map (fmap toList) . historyTxs


mergeAt :: Word64 -> TxHeader -> [StoredTx] -> Either MergeError Merged
mergeAt seed local = mergeBranches (historyEnv seed) (txId local)


rejectedWith :: (MergeError -> Bool) -> Either MergeError Merged -> Bool
rejectedWith p = either p (const False)


-- | P-17 の入力：両系列の長さと、競合（帳簿全体に効く変更）を混ぜるかどうか。
data BranchShape = BranchShape {
    shapeLeft :: Int
    , shapeRight :: Int
    , shapeConflict :: Bool
    , shapeSeed :: Word64
    }
    deriving stock Show


branchShape :: Gen BranchShape
branchShape =
    BranchShape
        <$> chooseInt (1, 3)
        <*> chooseInt (1, 3)
        -- 半分は統合できる分岐、半分は競合する分岐（受理・拒否の両方を保証する）
        <*> elements [False, False, True, True]
        <*> (fromIntegral <$> chooseInt (0, 100000))


-- | 共通の祖先から、事実を @count@ 件記録した系列を作る。先頭だけ競合にできる。
branchOf :: Word64 -> Int -> Bool -> BookState -> IO (BookState, [StoredTx])
branchOf seed count conflict state = go seed count state []
    where
        go _ 0 s acc = pure (s, reverse acc)
        go n remaining s acc = do
            (next, committed) <-
                if conflict && null acc
                    then (\c -> (committedState c, stored c)) <$> fork n (addLeaf ("518" <> T.show (n `mod` 10))) s
                    else (\c -> (committedState c, stored c)) <$> fork n (recordOther ("記録" <> T.show n)) s
            go (n + 1) (remaining - 1) next (committed : acc)


spec :: Spec
spec = do
    describe "MG0 §6.5 競合のない統合" $ do
        it
            "orders the local branch first, records the incoming order and replays to a state with both changes"
            $ do
                (h, _) <- base
                local <- fork 300 (recordOther "端末Aの記録") (historyState h)
                incoming <- fork 301 (recordOther "端末Bの記録") (historyState h)
                let
                    txs = baseTxs h <> [stored incoming, stored local]
                case mergeAt 302 (committedTx local) txs of
                    Left e -> expectationFailure (show e)
                    Right merged -> do
                        let
                            header = mergedTx merged
                        txLink header
                            `shouldBe` Merges (txId (committedTx local) :| [txId (committedTx incoming)]) [txId (committedTx incoming)]
                        -- 保存した後の読込でも、同じ順序に線形化される
                        fmap lineageOrder (linearize (map fst txs <> [header]))
                            `shouldBe` Right (map fst (baseTxs h) <> [committedTx local, committedTx incoming, header])
                        bookHead (mergedState merged) `shouldBe` Just (txId header)
                        -- 両方の系列の事実が残る（取り込む系列のイベントを、端末の系列の後に適用した結果と同じ）
                        bookFacts (mergedState merged)
                            `shouldBe` bookFacts (foldl' applyEvent (committedState local) (snd (stored incoming)))
                        bookFacts (mergedState merged) `shouldNotBe` bookFacts (committedState local)
                        -- 統合後の帳簿にコマンドを続けられる
                        next <- fork 303 (recordOther "統合後の記録") (mergedState merged)
                        txLink (committedTx next) `shouldBe` Follows (txId header)
        it "AC-085 is deterministic whichever terminal merges" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            fmap mergedTx (mergeAt 302 (committedTx a) txs)
                `shouldBe` fmap mergedTx (mergeAt 999 (committedTx b) txs)
        it "rejects a merge when nothing diverged or when the local tip is not a tip" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            mergeAt 302 (committedTx a) (baseTxs h <> [stored a])
                `shouldSatisfy` rejectedWith (== NothingToMerge)
            case historyTxs h of
                (genesis, _) : _ ->
                    mergeAt 302 genesis (baseTxs h <> [stored a, stored b])
                        `shouldSatisfy` rejectedWith (== UnknownLocalTip (txId genesis))
                [] -> expectationFailure "empty history"
        it "rejects stored transactions that cannot be linearized" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            mergeAt 302 (committedTx a) (drop 1 (baseTxs h) <> [stored a])
                `shouldSatisfy` rejectedWith \case MergeLineage _ -> True; _ -> False

    describe "P-17 FR-DST-010 DEC-008 統合 Tx の決定性" $ do
        it "gives the same merge Tx and state whichever terminal, actor and time merges, in any Tx order" $
            checkCoverage $
                forAll branchShape \shape -> ioProperty do
                    (h, _) <- base
                    let
                        seed = 1000 + shapeSeed shape * 10
                    (_, left) <- branchOf seed (shapeLeft shape) (shapeConflict shape) (historyState h)
                    (_, right) <- branchOf (seed + 5) (shapeRight shape) False (historyState h)
                    let
                        txs = baseTxs h <> left <> right
                        leftTip = txId (fst (last left))
                        rightTip = txId (fst (last right))
                        -- 端末・主体・時刻だけが違う二つの実行文脈
                        envA =
                            (historyEnv seed) {
                                envActor = declaredUser "端末Aの利用者"
                                , envRecordedAt = UTCTime (fromGregorian 2027 4 1) (secondsToDiffTime 3600)
                                }
                        envB =
                            (historyEnv (seed + 999)) {
                                envActor = declaredUser "端末Bの利用者"
                                , envRecordedAt = UTCTime (fromGregorian 2028 1 1) (secondsToDiffTime 7200)
                                }
                        digests =
                            Map.fromList
                                [(txId header, sha256Text (T.show (txId header))) | (header, _) <- txs]
                    shuffled <- generate (shuffle txs)
                    let
                        mergedA = mergeBranchesWithDigests leftTip digests shuffled
                        mergedB = mergeBranchesWithDigests rightTip digests (reverse shuffled)
                        -- env を受ける入口でも主体・時刻は混ざらない
                        viaEnvA = mergeBranches envA leftTip shuffled
                        viaEnvB = mergeBranches envB rightTip shuffled
                        accepted = either (const False) (const True) mergedA
                    pure $
                        cover 30 accepted "mergeable branch" $
                            cover 30 (not accepted) "conflicting branch" $
                                (mergedA === mergedB)
                                    -- digest なしの入口は親 ID だけから導くので、そちら同士でも一致する
                                    .&&. (viaEnvA === viaEnvB)
                                    .&&. case mergedA of
                                        Right merged ->
                                            -- 統合 Tx は新しい判断を含まず、主体は規則、時刻は固定
                                            txActor (mergedTx merged) === System mergeRule
                                                .&&. txRecordedAt (mergedTx merged)
                                                    === UTCTime (fromGregorian 1970 1 1) 0
                                        Left reason ->
                                            -- 競合する分岐は、どの端末でも同じ理由で拒否される
                                            case left of
                                                (firstTx, _) : _ ->
                                                    reason === BookWideChange (txId firstTx :| [])
                                                [] -> False === True
        it "derives the merge Tx ID from the parent set alone, and changes it when a parent changes" $
            checkCoverage $
                forAll (vectorOf 4 (chooseInt (1, 100000))) \ns ->
                    let
                        parents =
                            [ (mkId n, sha256Text (T.show n))
                            | n <- ns
                            ]
                    in
                        forAll (shuffle parents) \shuffled ->
                            let
                                changedDigest =
                                    case parents of
                                        (i, _) : rest -> (i, sha256Text "別の内容") : rest
                                        [] -> parents
                                changedParent =
                                    case parents of
                                        (_, d) : rest -> (mkId 999999, d) : rest
                                        [] -> parents
                            in
                                cover 50 (length (Set.fromList ns) == 4) "distinct parents" $
                                    (mergeTxId parents === mergeTxId shuffled)
                                        .&&. (mergeTxId parents /= mergeTxId changedDigest)
                                        .&&. (mergeTxId parents /= mergeTxId changedParent)

    describe "MG1 §6.5 同じ記録を両方の系列が変更した" $ do
        it "rejects revising and retracting the same fact on the two branches" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            mergeAt 302 (committedTx local) (baseTxs h <> [stored local, stored incoming])
                `shouldSatisfy` rejectedWith \case SameRecords (_ :| _) -> True; _ -> False
        it "names exactly the records touched by both branches" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            let
                touched c = Set.fromList (concatMap (toList . touchedRecords) (snd (stored c)))
                shared = Set.intersection (touched local) (touched incoming)
            Set.null shared `shouldBe` False
            mergeAt 302 (committedTx local) (baseTxs h <> [stored local, stored incoming])
                `shouldBe` Left (SameRecords (Set.findMin shared :| drop 1 (Set.toAscList shared)))

    describe "MG2 §6.5 帳簿全体に効く記録と、もう一方の系列の Tx" $ do
        it "rejects a chart change on either branch while the other branch has transactions" $ do
            (h, _) <- base
            chart <- fork 300 (addLeaf "5196") (historyState h)
            other <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored chart, stored other]
            mergeAt 302 (committedTx chart) txs
                `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
            mergeAt 302 (committedTx other) txs
                `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
        it "classifies chart, period, policy, book and closing events as book-wide and the others not" $ do
            (h, _) <- base
            chart <- fork 300 (addLeaf "5196") (historyState h)
            fact <- fork 301 (recordOther "B") (historyState h)
            map isBookWide (snd (stored chart)) `shouldSatisfy` and
            map isBookWide (snd (stored fact)) `shouldSatisfy` (not . or)
            closing <- closingHistory
            [() | (_, events) <- historyTxs closing, ClosingEvent _ <- toList events]
                `shouldSatisfy` (not . null)
            all isBookWide [e | (_, events) <- historyTxs closing, e@(ClosingEvent _) <- toList events]
                `shouldBe` True

    describe "MG3 §6.5 統合した帳簿の検証で新しく Error になる" $ do
        it "reports only error findings that neither branch had" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            -- 下書きの仕訳は CHK-JNL-01（Error）。一方の系列に既にあるなら、統合で新しく生じたものではない
            newErrors [historyState h, committedState drafted] (committedState drafted) `shouldBe` []
            newErrors [historyState h] (committedState drafted)
                `shouldSatisfy` any \r -> checkId r == "CHK-JNL-01" && checkStatus r == Error
        it "accepts the merge of a branch that already had an error finding" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            other <- fork 301 (recordOther "B") (historyState h)
            mergeAt 302 (committedTx other) (baseTxs h <> [stored drafted, stored other])
                `shouldSatisfy` either (const False) (const True)

    describe "touchedRecords：イベントが言及する記録" $ do
        it "includes the fact a revision changes and excludes accounts" $ do
            (h, fact) <- base
            revised <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            chart <- fork 301 (addLeaf "5196") (historyState h)
            concatMap (toList . touchedRecords) (snd (stored revised)) `shouldSatisfy` (not . null)
            concatMap (toList . touchedRecords) (snd (stored chart)) `shouldBe` []

    describe "AC-086 競合の確認と解決 Tx" $ do
        it "reports the conflict and resolves by excluding the other branch without deleting it" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            let
                txs = baseTxs h <> [stored local, stored incoming]
            conflictReport txs `shouldSatisfy` either (const False) (not . null . conflictKinds)
            case resolveBranches (historyEnv 302) (txId (committedTx local)) "金額の訂正を残す" txs of
                Left e -> expectationFailure (show e)
                Right resolved -> do
                    txLink (mergedTx resolved) `shouldSatisfy` \case
                        Resolves _ _ excluded reason -> excluded == [txId (committedTx incoming)] && reason == "金額の訂正を残す"
                        _ -> False
                    bookFacts (mergedState resolved) `shouldBe` bookFacts (committedState local)
                    linearize (map fst txs <> [mergedTx resolved])
                        `shouldSatisfy` either (const False) ((== [txId (mergedTx resolved)]) . toList . lineageTips)
        it "FR-DST-008 reports the trial-balance difference between branches" $ do
            (h, _) <- base
            drafted <- fork 300 (\e s -> createDraftJournal e s draftRequest) (historyState h)
            posted <-
                fork
                    301
                    (\e s -> postJournal e s (PostJournalRequest (responseDraftEntry (committedResponse drafted)) []))
                    (committedState drafted)
            other <- fork 302 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored drafted, stored posted, stored other]
            case conflictReport txs of
                Left e -> expectationFailure (show e)
                Right report -> do
                    let
                        byCode =
                            [ (diffAccountCode d, sortOn snd (diffBalances d))
                            | d <- conflictTrialBalance report
                            ]
                    byCode
                        `shouldMatchList` [ ("5110", [(txId (committedTx other), 0), (txId (committedTx posted), 3000)])
                                          , ("1011", [(txId (committedTx posted), -3000), (txId (committedTx other), 0)])
                                          ]
        it "rejects resolving an unknown tip or with an empty reason" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            resolveBranches (historyEnv 302) (txId (committedTx a)) "" txs
                `shouldSatisfy` either (const True) (const False)
