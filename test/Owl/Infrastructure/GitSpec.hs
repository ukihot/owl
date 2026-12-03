-- | Git との統合（設計書 accounting-change-design §6.4）。一時リポジトリで分岐・統合を確かめる。git がなければ保留。
module Owl.Infrastructure.GitSpec (spec) where

import Control.Monad (void)
import Data.Foldable (toList)
import Data.List (sort)
import Data.Text (Text)
import Data.Word (Word64)
import System.Directory (findExecutable)
import System.FilePath (makeRelative, (</>))
import System.Process (readProcess)
import Test.Hspec

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Command.Fact.RecordFact (recordFact)
import Owl.Application.Command.Merge (Merged (..), mergeBranches)
import Owl.Application.Port.Fact.RecordFact
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Domain.Book hiding (createBook)
import Owl.Domain.Fact (InitialFactStatus (..))
import Owl.Infrastructure.Git
import Owl.Infrastructure.TxStore
import Support.AppFixtures (createRequest, purchaseContent)
import Support.History
import Support.TempDir (withTempDir)


-- | 利用者の設定に依存しないよう、リポジトリに作者を設定する。
initRepo :: FilePath -> IO ()
initRepo root = do
    run ["init", "--quiet"]
    run ["config", "user.name", "owl-test"]
    run ["config", "user.email", "owl-test@example.invalid"]
    run ["config", "commit.gpgsign", "false"]
    where
        run args = void (readProcess "git" ("-C" : root : args) "")


gitIn :: FilePath -> [String] -> IO String
gitIn root args = readProcess "git" ("-C" : root : args) ""


saved :: FilePath -> [TxHeader] -> Committed r -> IO FilePath
saved root expected c =
    saveTx root (map txId expected) (committedTx c) (toList (committedEvents c))
        >>= either (fail . show) pure


committed :: FilePath -> [FilePath] -> String -> IO ()
committed root paths message = commitPaths root paths message >>= either (fail . show) pure


recordOther :: Word64 -> Text -> BookState -> IO (Committed RecordFactResponse)
recordOther seed description s =
    either
        (fail . show)
        pure
        ( recordFact
            (historyEnv seed)
            s
            (RecordFactRequest purchaseContent {fcDescription = description} AsConfirmed "手入力")
        )


spec :: Spec
spec = do
    available <- runIO (findExecutable "git")
    describe "GT1 §6.4 Git のブランチと統合" $
        it
            "commits transactions, unions branches by a Git merge and completes the merge with an OWL merge transaction" $
            case available of
                Nothing -> pendingWith "git が見つからない"
                Just _ -> withTempDir \root -> do
                    initRepo root
                    -- 帳簿の作成
                    h <- recording \r -> void (commit r "create book" \e s -> createBook e s createRequest)
                    genesis <- case historyTxs h of
                        [(g, es)] -> saveTx root [] g (toList es) >>= either (fail . show) (\p -> pure (g, p))
                        other -> fail ("unexpected history: " <> show (length other))
                    committed root [snd genesis] "帳簿の作成"
                    trackedTxFiles root `shouldReturn` Right [txPath (fst genesis)]
                    mainBranch <- takeWhile (/= '\n') <$> gitIn root ["rev-parse", "--abbrev-ref", "HEAD"]
                    let
                        base = historyState h
                    -- 別のブランチで事実を記録する
                    _ <- gitIn root ["checkout", "--quiet", "-b", "other"]
                    incoming <- recordOther 401 "ブランチの記録" base
                    incomingPath <- saved root [fst genesis] incoming
                    committed root [incomingPath] "ブランチの記録"
                    -- 元のブランチでも事実を記録し、Git で統合する
                    _ <- gitIn root ["checkout", "--quiet", mainBranch]
                    local <- recordOther 400 "端末の記録" base
                    localPath <- saved root [fst genesis] local
                    committed root [localPath] "端末の記録"
                    _ <- gitIn root ["merge", "--quiet", "--no-edit", "other"]
                    -- Git の統合だけでは、会計上は分岐したまま
                    (lineage, _) <- loadBook root >>= either (fail . show) pure
                    isDiverged lineage `shouldBe` True
                    -- OWL の統合 Tx を追記して、初めて統合になる
                    txs <- loadTxs root >>= either (fail . show) pure
                    merged <- either (fail . show) pure (mergeBranches (historyEnv 402) (txId (committedTx local)) txs)
                    mergePath <-
                        saveTx root [txId (committedTx local), txId (committedTx incoming)] (mergedTx merged) []
                            >>= either (fail . show) pure
                    committed root [mergePath] "統合"
                    (linear, state) <- loadBook root >>= either (fail . show) pure
                    isDiverged linear `shouldBe` False
                    state `shouldBe` mergedState merged
                    files <- txFiles root
                    files `shouldBe` sort [root </> txPath (fst genesis), localPath, incomingPath, mergePath]
                    trackedTxFiles root `shouldReturn` Right (map (makeRelative root) files)
