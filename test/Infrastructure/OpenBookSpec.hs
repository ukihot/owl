-- | 開いている帳簿：ユースケースの実行と Canonical Store への保存（NFR-REL-001, E-STO-002）。
module Infrastructure.OpenBookSpec (spec) where

import System.Directory (removeFile)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env (Committed)
import Application.Command.Error (AppError (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Book (bookLedger, emptyBookState)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Infrastructure.OpenBook
import Infrastructure.Store.Manifest (saveSeen, seenFile)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx (loadBook, storedTxs, stxObject)
import Query.NetworkPulse (TrustCheck (..))
import Support.AppFixtures (createRequest, purchase)
import Support.Store (initializeTestBook, storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Ledger.Journal qualified as Journal


opened :: FilePath -> IO OpenBook
opened root = do
    initializeTestBook testPeer root
    openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure


ran :: IO (Either Failure (OpenBook, r)) -> IO OpenBook
ran action = action >>= either (fail . ("expected a saved use case, got " <>) . show) (pure . fst)


spec :: Spec
spec = describe "OpenBook" $ do
    it "opens a folder without transactions as a book not yet created" $ withTempDir \root -> do
        s <- opened root
        (openedTips s, openedDiverged s) `shouldBe` ([], False)
        openedState s `shouldBe` emptyBookState
    it "NFR-REL-001 saves each committed use case and reads the same book back after reopening" $ withTempDir \root -> do
        created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
        recorded <- ran (runUseCase created \env st -> recordTransaction env st purchase)
        length (Journal.findPostedEntries (bookLedger (openedState recorded))) `shouldBe` 1
        reopened <- opened root
        openedState reopened `shouldBe` openedState recorded
        openedTips reopened `shouldBe` openedTips recorded
        storedTxCount root `shouldReturn` 2
    it "NFR-REL-001 writes nothing when the use case refuses" $ withTempDir \root -> do
        s <- opened root
        result <- runUseCase s \_ _ -> Left NothingToRecord :: Either AppError (Committed ())
        either Just (const Nothing) result `shouldBe` Just (Refused NothingToRecord)
        storedTxCount root `shouldReturn` 0
    it "E-STO-002 refuses to save over a book another session changed since it was opened" $ withTempDir \root -> do
        first <- opened root
        second <- opened root
        _ <- ran (runUseCase first \env st -> createBook env st createRequest)
        result <- runUseCase second \env st -> createBook env st createRequest
        case result of
            Left (NotSaved (Stale [] [_])) -> pure ()
            other -> expectationFailure ("expected a stale write, got " <> show (either Just (const Nothing) other))
        storedTxCount root `shouldReturn` 1
    describe "9.4.2 9.4.3 右下に流す正本の確認" $ do
        let
            twoTxs root = do
                created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
                ran (runUseCase created \env st -> recordTransaction env st purchase)
        it "a book without transactions reports no checks" $ withTempDir \root ->
            openedChecks <$> opened root `shouldReturn` []
        it "reports what was verified on opening" $ withTempDir \root -> do
            _ <- twoTxs root
            openedChecks <$> opened root
                `shouldReturn` [ChainVerified 2, SignaturesVerified 2, ManifestMatched 2 1, NoRollback]
        it "reports each save with the new manifest number and the start of its TxDigest" $ withTempDir \root -> do
            recorded <- twoTxs root
            case openedChecks recorded of
                [TxSealed 2 digest] -> T.length digest `shouldBe` 12
                other -> expectationFailure ("expected one sealed tx, got " <> show other)
        it "FR-SYN-007 reports a suspected rollback instead of claiming none" $ withTempDir \root -> do
            _ <- twoTxs root
            saveSeen root (Map.fromList [(testPeer, 9)])
            openedChecks <$> opened root
                `shouldReturn` [ChainVerified 2, SignaturesVerified 2, ManifestMatched 2 1, RollbackSuspected 2 9]
        it "FR-SYN-007 does not claim no rollback when the record of seen manifests is unreadable" $ withTempDir \root -> do
            _ <- twoTxs root
            BS.writeFile (seenFile root) "broken = ["
            checks <- openedChecks <$> opened root
            checks `shouldSatisfy` elem RollbackUndetectable
            checks `shouldSatisfy` notElem NoRollback
        it "9.4.2 reports a mismatch with the manifest instead of a verified chain" $ withTempDir \root -> do
            recorded <- twoTxs root
            stored <- loadBook testKeys root testPeer >>= either (fail . show) pure
            -- 保存オブジェクトの列挙順は Tx の順序と無関係。親を残し、末端だけを欠落させる。
            case openedTips recorded of
                [tip] | Just tx <- Map.lookup tip (storedTxs stored) -> do
                    removeFile (objectPath root (stxObject tx))
                    reopened <- opened root
                    reportProblems (openedReport reopened) `shouldContain` [TipMissing tip]
                    let
                        checks = openedChecks reopened
                    [c | c@(IntegrityBroken _) <- checks] `shouldSatisfy` (not . null)
                    [c | c@(ChainVerified _) <- checks] `shouldBe` []
                tips -> expectationFailure ("expected one stored tip, got " <> show tips)
