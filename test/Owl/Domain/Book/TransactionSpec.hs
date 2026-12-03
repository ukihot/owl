-- | Tx の親子関係・線形化・再生（設計書 accounting-change-design §6.1・§6.3・§6.4）。
module Owl.Domain.Book.TransactionSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word64)
import Test.Hspec
import Test.QuickCheck (forAll, shuffle)

import Owl.Application.Command.Chart.AddAccount (addAccount)
import Owl.Application.Command.Env (CommandEnv, Committed (..))
import Owl.Application.Command.Error (AppError)
import Owl.Application.Port.Chart.AddAccount
import Owl.Domain.Book
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Shared.Id (Id, Kind (KTx))
import Support.Fixtures (day, mkId)
import Support.History


type TxId = Id 'KTx


headers :: History -> [TxHeader]
headers = map fst . historyTxs


replayable :: History -> [(TxHeader, [DomainEvent])]
replayable = map (fmap toList) . historyTxs


replayAll :: [(TxHeader, [DomainEvent])] -> Either TransactionError BookState
replayAll = foldl' (\acc (h, es) -> acc >>= replayTransaction h es) (Right emptyBookState)


-- | 記録しないまま、与えた状態に続く Tx を作る（分岐の一方の系列）。
fork
    :: Word64
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> BookState
    -> IO (Committed r)
fork seed run state = either (fail . show) pure (run (historyEnv seed) state)


addLeaf :: Text -> CommandEnv -> BookState -> Either AppError (Committed AddAccountResponse)
addLeaf code e s = addAccount e s (AddAccountRequest code "分岐で追加" "51" True False False False)


mergeOf :: TxHeader -> TxId -> NonEmpty TxId -> [TxId] -> TxHeader
mergeOf template m parents order =
    template {txId = m, txLink = Merges parents order, txRecordedAt = UTCTime (day 2027 4 1) 0}


-- | 共通の祖先（base の末端）から分かれた、Tx 一つずつの二つの系列。
data Branches = Branches History (Committed AddAccountResponse) (Committed AddAccountResponse)


branches :: History -> IO Branches
branches h = do
    a <- fork 200 (addLeaf "5196") (historyState h)
    b <- fork 201 (addLeaf "5195") (historyState h)
    pure (Branches h a b)


tipsOf :: Lineage -> [TxId]
tipsOf = toList . lineageTips


lastOf :: [a] -> [a]
lastOf = foldr (\x acc -> if null acc then [x] else acc) []


hasError :: (LineageError -> Bool) -> Either [LineageError] Lineage -> Bool
hasError p = \case
    Left es -> any p es
    Right _ -> False


rejected :: Either e a -> Bool
rejected = either (const True) (const False)


spec :: Spec
spec = do
    describe "TX1 DR-013 TxLink：コマンドの記録は現在の末端に続く" $ do
        it "starts a book with Genesis and chains every later transaction to the previous head" $ do
            h <- closingHistory
            case map txLink (headers h) of
                Genesis : rest -> rest `shouldBe` zipWith (\_ parent -> Follows (txId parent)) rest (headers h)
                links -> expectationFailure ("missing genesis: " <> show (take 1 links))
        it "rejects a merge link, a stale parent and a second genesis in applyTransaction" $ do
            h <- closingHistory
            case historyTxs h of
                (genesis, events) : (second, _) : _ -> do
                    let
                        state = historyState h
                        wrong = Left (WrongTransactionParent (bookHead state))
                    applyTransaction genesis {txId = mkId 9001, txLink = Follows (txId second)} events state
                        `shouldBe` wrong
                    applyTransaction
                        genesis {txId = mkId 9002, txLink = Merges (txId genesis :| [txId second]) []}
                        events
                        state
                        `shouldBe` wrong
                    applyTransaction genesis {txId = mkId 9003} events state `shouldBe` wrong
                _ -> expectationFailure "history too short"

    describe "TX2 NFR-REL-001 replayTransaction：保存した Tx の再生" $ do
        it "rebuilds exactly the recorded state of the rich history" $ do
            h <- richHistory
            replayAll (replayable h) `shouldBe` Right (historyState h)
        it "rebuilds exactly the recorded state of the closing history" $ do
            h <- closingHistory
            replayAll (replayable h) `shouldBe` Right (historyState h)
        it "rejects a transaction whose parent has not been applied" $ do
            h <- closingHistory
            case replayable h of
                genesis : (second, _) : (third, events) : _ ->
                    (replayAll [genesis] >>= replayTransaction third events)
                        `shouldBe` Left (UnappliedParent (txId second))
                _ -> expectationFailure "history too short"
        it "rejects a second genesis, an empty normal transaction and a duplicate" $ do
            h <- closingHistory
            case replayable h of
                genesis@(g, events) : (n, _) : _ -> do
                    let
                        applied = replayAll [genesis]
                    (applied >>= replayTransaction g {txId = mkId 9010} events) `shouldBe` Left UnexpectedGenesis
                    (applied >>= replayTransaction n []) `shouldBe` Left EmptyTransaction
                    (applied >>= replayTransaction g events) `shouldBe` Left (DuplicateTransaction (txId g))
                    replayTransaction g [] emptyBookState `shouldBe` Left EmptyTransaction
                _ -> expectationFailure "history too short"
        it "rejects a transaction of another book" $ do
            h <- closingHistory
            case replayable h of
                genesis : (n, events) : _ ->
                    (replayAll [genesis] >>= replayTransaction n {txBook = mkId 3000} events)
                        `shouldSatisfy` \case Left (ForeignTransaction _ _) -> True; _ -> False
                _ -> expectationFailure "history too short"

    describe "TX3 統合 Tx の再生" $ do
        it
            "replays both branches and the merge, keeps both changes and accepts a command following the merge"
            $ do
                Branches h a b <- branches =<< closingHistory
                let
                    ta = committedTx a
                    tb = committedTx b
                    m = mergeOf ta (mkId 9100) (txId ta :| [txId tb]) [txId tb]
                    txs = replayable h <> [(ta, toList (committedEvents a)), (tb, toList (committedEvents b)), (m, [])]
                case replayAll txs of
                    Left e -> expectationFailure (show e)
                    Right merged -> do
                        bookHead merged `shouldBe` Just (mkId 9100)
                        next <- fork 202 (addLeaf "5194") merged
                        txLink (committedTx next) `shouldBe` Follows (mkId 9100)
                        -- 両方の系列で追加した科目が残っているので、もう一度は追加できない
                        addLeaf "5196" (historyEnv 203) merged `shouldSatisfy` rejected
                        addLeaf "5195" (historyEnv 203) merged `shouldSatisfy` rejected
        it "rejects a merge carrying events, a merge with one parent and a merge before its parents" $ do
            Branches h a b <- branches =<< closingHistory
            let
                ta = committedTx a
                tb = committedTx b
                ok = mergeOf ta (mkId 9100) (txId ta :| [txId tb]) [txId tb]
                lonely = mergeOf ta (mkId 9101) (txId ta :| []) []
                applied = replayAll (replayable h <> [(ta, toList (committedEvents a))])
            (applied >>= replayTransaction ok (toList (committedEvents b))) `shouldBe` Left MergeWithEvents
            (applied >>= replayTransaction lonely []) `shouldBe` Left MergeWithSingleParent
            (applied >>= replayTransaction ok []) `shouldBe` Left (UnappliedParent (txId tb))

    describe "TX4 DR-013 linearize：親子関係だけで再生の順序を決める" $ do
        it "orders a single chain by parent links" $ do
            h <- richHistory
            let
                hs = headers h
            case linearize hs of
                Right l -> do
                    lineageOrder l `shouldBe` hs
                    tipsOf l `shouldBe` map txId (lastOf hs)
                    isDiverged l `shouldBe` False
                Left e -> expectationFailure (show e)
        beforeAll closingHistory $
            it "does not depend on the order in which files were enumerated" $
                \h -> forAll (shuffle (headers h)) \shuffled -> fmap lineageOrder (linearize shuffled) == Right (headers h)
        it "detects diverged branches and orders them by the UUID of each branch's first transaction" $ do
            Branches h a b <- branches =<< closingHistory
            let
                ta = committedTx a
                tb = committedTx b
            case linearize (headers h <> [tb, ta]) of
                Right l -> do
                    isDiverged l `shouldBe` True
                    lineageOrder l `shouldBe` headers h <> [ta, tb]
                    tipsOf l `shouldBe` [txId ta, txId tb]
                Left e -> expectationFailure (show e)
            -- 系列の UUID の大小が逆なら、順序も逆になる
            c <- fork 199 (addLeaf "5193") (historyState h)
            case linearize (headers h <> [ta, committedTx c]) of
                Right l -> lineageOrder l `shouldBe` headers h <> [committedTx c, ta]
                Left e -> expectationFailure (show e)
        it "follows the merge order recorded in the merge transaction" $ do
            Branches h a b <- branches =<< closingHistory
            let
                ta = committedTx a
                tb = committedTx b
                -- UUID の小さい系列（a）を後に取り込んでも、order が再生の順序を決める
                m = mergeOf tb (mkId 9100) (txId tb :| [txId ta]) [txId ta]
            case linearize (m : headers h <> [ta, tb]) of
                Right l -> do
                    isDiverged l `shouldBe` False
                    lineageOrder l `shouldBe` headers h <> [tb, ta, m]
                    tipsOf l `shouldBe` [mkId 9100]
                Left e -> expectationFailure (show e)

    describe "TX5 linearize の異常系" $ do
        it "rejects duplicate transactions" $ do
            h <- closingHistory
            let
                hs = headers h
            linearize (hs <> take 1 (drop 3 hs)) `shouldSatisfy` hasError \case DuplicateTx _ -> True; _ -> False
        it "rejects a missing parent (a transaction removed from the middle)" $ do
            h <- closingHistory
            case headers h of
                g : removed : orphan : rest ->
                    linearize (g : orphan : rest)
                        `shouldSatisfy` hasError (== MissingParent (txId orphan) (txId removed))
                _ -> expectationFailure "history too short"
        it "rejects no genesis and several genesis transactions" $ do
            h <- closingHistory
            case headers h of
                g : rest -> do
                    linearize [] `shouldSatisfy` hasError (== NoGenesis)
                    linearize rest `shouldSatisfy` hasError (== NoGenesis)
                    linearize (g {txId = mkId 9200} : g : rest)
                        `shouldSatisfy` hasError \case MultipleGenesis _ -> True; _ -> False
                [] -> expectationFailure "empty history"
        it "rejects a cycle of parent links" $ do
            h <- closingHistory
            case headers h of
                g : _ -> do
                    let
                        x = g {txId = mkId 9300, txLink = Follows (mkId 9301)}
                        y = g {txId = mkId 9301, txLink = Follows (mkId 9300)}
                    linearize [g, x, y] `shouldSatisfy` hasError \case CyclicTx _ -> True; _ -> False
                [] -> expectationFailure "empty history"
        it
            "accepts a valid merge and rejects one parent, an incomplete order, a foreign entry and a misordered entry"
            $ do
                Branches h a b <- branches =<< closingHistory
                c <- fork 203 (addLeaf "5192") (committedState b)
                let
                    ta = committedTx a
                    tb = committedTx b
                    tc = committedTx c
                    base = headers h <> [ta, tb, tc]
                    invalid m = linearize (base <> [m]) `shouldSatisfy` hasError (== InvalidMerge (txId m))
                linearize (base <> [mergeOf ta (mkId 9400) (txId ta :| [txId tc]) [txId tb, txId tc]])
                    `shouldSatisfy` either (const False) (not . isDiverged)
                invalid (mergeOf ta (mkId 9401) (txId ta :| []) [])
                invalid (mergeOf ta (mkId 9402) (txId ta :| [txId tc]) [txId tc])
                invalid (mergeOf ta (mkId 9403) (txId ta :| [txId tc]) [txId tb, txId tc, txId ta])
                invalid (mergeOf ta (mkId 9404) (txId ta :| [txId tc]) [txId tc, txId tb])
