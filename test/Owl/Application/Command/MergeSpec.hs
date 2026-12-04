-- | 分岐した系列の統合（設計書 9.3.3・9.11.7、MG1〜MG3）。
module Owl.Application.Command.MergeSpec (spec) where

import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Word (Word64)
import Test.Hspec

import Data.Set qualified as Set

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Command.Chart.AddAccount (addAccount)
import Owl.Application.Command.Env (CommandEnv, Committed (..))
import Owl.Application.Command.Error (AppError)
import Owl.Application.Command.Fact.RecordFact (recordFact)
import Owl.Application.Command.Fact.RetractFact (retractFact)
import Owl.Application.Command.Fact.ReviseFact (reviseFact)
import Owl.Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Owl.Application.Command.Merge
import Owl.Application.Port.Chart.AddAccount
import Owl.Application.Port.Fact.RecordFact
import Owl.Application.Port.Fact.RetractFact
import Owl.Application.Port.Fact.ReviseFact
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Domain.Book hiding (createBook)
import Owl.Domain.Event (DomainEvent (..), isBookWide, touchedRecords)
import Owl.Domain.Fact (InitialFactStatus (..))
import Owl.Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Support.AppFixtures (createRequest, draftRequest, purchaseContent)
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
        it "puts the branch of the merging terminal first whichever branch it is" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            fmap (txLink . mergedTx) (mergeAt 302 (committedTx b) txs)
                `shouldBe` Right (Merges (txId (committedTx b) :| [txId (committedTx a)]) [txId (committedTx a)])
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
