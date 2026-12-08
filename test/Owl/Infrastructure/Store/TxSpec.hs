-- | Tx の保存と読込（設計書 9.5・9.6）。
module Owl.Infrastructure.Store.TxSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Word (Word64)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , removeDirectory
    , removeFile
    )
import System.FilePath (makeRelative, takeDirectory, (</>))
import Test.Hspec

import Data.ByteString.Lazy qualified as LBS

import Owl.Application.Command.Chart.AddAccount (addAccount)
import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Command.Merge (mergeBranches)
import Owl.Application.Port.Chart.AddAccount
import Owl.Domain.Book
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Shared.Id (Id, Kind (KTx))
import Owl.Infrastructure.Codec (encodeTx)
import Owl.Infrastructure.Store.Tx
import Support.Fixtures (mkId)
import Support.History
import Support.TempDir (withTempDir)


type StoredTx = (TxHeader, [DomainEvent])


storedTxs :: History -> [StoredTx]
storedTxs = map (fmap toList) . historyTxs


stored :: Committed r -> StoredTx
stored c = (committedTx c, toList (committedEvents c))


-- | 記録した順に、直前の末端を期待して保存する（コマンドの記録と同じ手順）。
saveAll :: FilePath -> [StoredTx] -> IO ()
saveAll root txs =
    for_ (zip ([] : map (pure . txId . fst) txs) txs) \(expected, (h, es)) ->
        appendTx root expected h es >>= either (fail . show) (const (pure ()))


loaded :: FilePath -> IO (Lineage, BookState)
loaded root = loadBook root >>= either (fail . show) pure


fork :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
fork seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


returnsSatisfying :: Show a => IO a -> (a -> Bool) -> Expectation
returnsSatisfying action p = action >>= (`shouldSatisfy` p)


tipOf :: [StoredTx] -> [Id 'KTx]
tipOf = foldl' (\_ (h, _) -> [txId h]) []


spec :: Spec
spec = around withTempDir do
    describe "TS1 NFR-REL-001 §6.3 保存 → 読込 → 再生で同じ状態になる" $ do
        it "restores exactly the recorded state and order of the rich history" \root -> do
            h <- richHistory
            saveAll root (storedTxs h)
            (lineage, state) <- loaded root
            state `shouldBe` historyState h
            lineageOrder lineage `shouldBe` map fst (historyTxs h)
            isDiverged lineage `shouldBe` False
        it "writes tx/<year>/<month>/<Tx ID>.json with the canonical encoding" \root -> do
            h <- closingHistory
            saveAll root (storedTxs h)
            case storedTxs h of
                (g, es) : _ -> do
                    files <- txFiles root
                    map (makeRelative root) files `shouldContain` [txPath g]
                    LBS.readFile (root </> txPath g) `shouldReturn` encodeTx g es
                [] -> expectationFailure "empty history"
        it "starts empty: no transaction files, no book" \root -> do
            txFiles root `shouldReturn` []
            loadBook root `shouldReturn` Left (StoreLineage [NoGenesis])

    describe "TS2 §6.2 排他と楽観的な検査" $ do
        it "rejects a stale writer and writes nothing" \root -> do
            h <- closingHistory
            case storedTxs h of
                first' : (second, es) : _ -> do
                    saveAll root [first']
                    appendTx root [] second es `shouldReturn` Left (Stale [] [txId (fst first')])
                    appendTx root [txId second] second es `shouldReturn` Left (Stale [txId second] [txId (fst first')])
                    length <$> txFiles root `shouldReturn` 1
                _ -> expectationFailure "history too short"
        it "never overwrites a stored transaction (a retried save)" \root -> do
            h <- closingHistory
            case storedTxs h of
                (g, es) : _ -> do
                    saveAll root [(g, es)]
                    appendTx root [txId g] g es `shouldReturn` Left (AlreadyStored (root </> txPath g))
                    LBS.readFile (root </> txPath g) `shouldReturn` encodeTx g es
                [] -> expectationFailure "empty history"
        it "rejects a writer while the lock is held, writes nothing and succeeds after release" \root -> do
            h <- closingHistory
            case storedTxs h of
                (g, es) : _ -> do
                    createDirectoryIfMissing True (root </> ".owl" </> "lock")
                    appendTx root [] g es `shouldReturn` Left (Locked (root </> ".owl" </> "lock"))
                    txFiles root `shouldReturn` []
                    removeDirectory (root </> ".owl" </> "lock")
                    appendTx root [] g es `returnsSatisfying` either (const False) (const True)
                [] -> expectationFailure "empty history"
        it "releases the lock after both a successful and a rejected write" \root -> do
            h <- closingHistory
            case storedTxs h of
                (g, es) : _ -> do
                    _ <- appendTx root [] g es
                    doesDirectoryExist (root </> ".owl" </> "lock") `shouldReturn` False
                    _ <- appendTx root [] g es
                    doesDirectoryExist (root </> ".owl" </> "lock") `shouldReturn` False
                [] -> expectationFailure "empty history"

    describe "TS3 §6.6 クラッシュ後の残骸と壊れたファイル" $ do
        it "reports a leftover temporary file without treating it as a transaction" \root -> do
            h <- closingHistory
            saveAll root (storedTxs h)
            createDirectoryIfMissing True (root </> ".owl" </> "tmp")
            LBS.writeFile (root </> ".owl" </> "tmp" </> "half-written.json") "{\"format\": 1"
            leftovers root `shouldReturn` [root </> ".owl" </> "tmp" </> "half-written.json"]
            (_, state) <- loaded root
            state `shouldBe` historyState h
        it "rejects a corrupt transaction file and names it" \root -> do
            h <- closingHistory
            saveAll root (storedTxs h)
            case storedTxs h of
                _ : (second, _) : _ -> do
                    LBS.writeFile (root </> txPath second) "{\"format\": 1, \"book\""
                    loadBook root `returnsSatisfying` \case
                        Left (Corrupt path _) -> path == root </> txPath second
                        _ -> False
                _ -> expectationFailure "history too short"
        it "rejects a transaction removed from the middle (detected as a missing parent)" \root -> do
            h <- closingHistory
            saveAll root (storedTxs h)
            case storedTxs h of
                _ : (removed, _) : (orphan, _) : _ -> do
                    removeFile (root </> txPath removed)
                    loadBook root `shouldReturn` Left (StoreLineage [MissingParent (txId orphan) (txId removed)])
                _ -> expectationFailure "history too short"
        it "rejects a transaction of another book" \root -> do
            h <- closingHistory
            saveAll root (storedTxs h)
            case storedTxs h of
                _ : (n, es) : _ -> do
                    -- 他の帳簿の Tx：同じ位置に、帳簿 ID だけ異なるファイルを置く
                    LBS.writeFile (root </> txPath n) (encodeTx n {txBook = mkId 3000} es)
                    loadBook root `returnsSatisfying` \case
                        Left (StoreReplay (ForeignTransaction _ _)) -> True
                        _ -> False
                _ -> expectationFailure "history too short"

    describe "TS4 §6.4 Git の統合でできた分岐と、統合 Tx" $ do
        it
            "detects branches from a union of files, refuses to write on them and accepts the merge transaction"
            \root -> do
                h <- closingHistory
                saveAll root (storedTxs h)
                let
                    txs = storedTxs h
                local <- fork 300 "5196" (historyState h)
                incoming <- fork 301 "5195" (historyState h)
                -- 端末の系列を保存し、取り込む系列のファイルを（Git の統合のように）置く
                appendTx root (tipOf txs) (committedTx local) (snd (stored local))
                    >>= either (fail . show) (const (pure ()))
                withTempDir \other -> do
                    saveAll other txs
                    appendTx other (tipOf txs) (committedTx incoming) (snd (stored incoming))
                        >>= either (fail . show) (const (pure ()))
                    createDirectoryIfMissing True (takeDirectory (root </> txPath (committedTx incoming)))
                    copyFile (other </> txPath (committedTx incoming)) (root </> txPath (committedTx incoming))
                (lineage, _) <- loaded root
                isDiverged lineage `shouldBe` True
                -- 分岐したままのコマンドの記録は拒否する
                next <- fork 302 "5194" (historyState h)
                appendTx root [txId (committedTx local)] (committedTx next) (snd (stored next)) `returnsSatisfying` \case
                    Left (Stale _ _) -> True
                    _ -> False
                -- 科目の追加は帳簿全体に効くので、競合として拒否される（MG2）
                all' <- loadTxs root >>= either (fail . show) pure
                case mergeBranches (historyEnv 303) (txId (committedTx local)) all' of
                    Left _ -> pure ()
                    Right _ -> expectationFailure "chart changes on both branches must conflict"
        it "saves the merge transaction of independent branches and replays to a linear book" \root -> do
            h <- closingHistory
            let
                txs = storedTxs h
            saveAll root txs
            a <- fork 300 "5196" (historyState h)
            appendTx root (tipOf txs) (committedTx a) (snd (stored a))
                >>= either (fail . show) (const (pure ()))
            -- もう一方の系列は、別の端末で作った Tx を置く
            b <- fork 301 "5195" (historyState h)
            withTempDir \other -> do
                saveAll other (txs <> [stored b])
                copyFile (other </> txPath (committedTx b)) (root </> txPath (committedTx b))
            all' <- loadTxs root >>= either (fail . show) pure
            -- 統合 Tx を、両方の末端を期待して保存する（ここでは統合の検証を経ずに、保存の手順だけを確かめる）
            let
                merge =
                    (committedTx a)
                        { txId = mergeId
                        , txLink = Merges (txId (committedTx a) :| [txId (committedTx b)]) [txId (committedTx b)]
                        }
            length all' `shouldBe` length txs + 2
            appendTx root [txId (committedTx a), txId (committedTx b)] merge []
                `returnsSatisfying` either (const False) (const True)
            (lineage, state) <- loaded root
            isDiverged lineage `shouldBe` False
            bookHead state `shouldBe` Just mergeId
    describe "TS5 9.9.1 告知に使う帳簿の要約" $ do
        let
            put root dir name = do
                createDirectoryIfMissing True (root </> "tx" </> dir)
                LBS.writeFile (root </> "tx" </> dir </> name) "{}"
        it "空の帳簿は 0 件" \root ->
            fst <$> storeDigest root `shouldReturn` 0
        it "Tx が増えれば数も要約も変わる" \root -> do
            put root ("2027" </> "01") "a.json"
            one <- storeDigest root
            put root ("2027" </> "02") "b.json"
            two <- storeDigest root
            (fst one, fst two) `shouldBe` (1, 2)
            snd one `shouldNotBe` snd two
        it "要約は Tx の ID の集合で決まり、置き場所（年月）や保存の順によらない" \root -> do
            put root ("2027" </> "01") "a.json"
            put root ("2027" </> "02") "b.json"
            first' <- storeDigest root
            withTempDir \other -> do
                -- 置き場所の順（b が先）と ID の順（a が先）が逆になるように置く
                put other ("2026" </> "03") "b.json"
                put other ("2028" </> "12") "a.json"
                storeDigest other `shouldReturn` first'
        it "Tx でないファイルは数えない" \root -> do
            put root ("2027" </> "01") "a.json"
            put root ("2027" </> "01") "a.json.tmp"
            fst <$> storeDigest root `shouldReturn` 1
    where
        mergeId = mkId 9100
