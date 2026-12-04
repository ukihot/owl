-- | 開いている帳簿：ユースケースの実行と Canonical Store への保存（NFR-REL-001, E-STO-002）。
module Owl.Interface.SessionSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Command.Env (Committed)
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Domain.Book (bookLedger, emptyBookState)
import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Infrastructure.TxStore (StoreError (..), txFiles)
import Owl.Interface.Session
import Support.AppFixtures (createRequest, purchase)
import Support.TempDir (withTempDir)

import Owl.Domain.Ledger.Journal qualified as Journal


opened :: FilePath -> IO Session
opened root = openSession (User "owner") root >>= either (fail . show) pure


ran :: IO (Either Failure (Session, r)) -> IO Session
ran action = action >>= either (fail . ("expected a saved use case, got " <>) . show) (pure . fst)


spec :: Spec
spec = describe "Session" $ do
    it "opens a folder without transactions as a book not yet created" $ withTempDir \root -> do
        s <- opened root
        (sessionTips s, sessionDiverged s) `shouldBe` ([], False)
        sessionState s `shouldBe` emptyBookState
    it "NFR-REL-001 saves each committed use case and reads the same book back after reopening" $ withTempDir \root -> do
        created <- ran . (`runUseCase` \env st -> createBook env st createRequest) =<< opened root
        recorded <- ran (runUseCase created \env st -> recordTransaction env st purchase)
        length (Journal.findPostedEntries (bookLedger (sessionState recorded))) `shouldBe` 1
        reopened <- opened root
        sessionState reopened `shouldBe` sessionState recorded
        sessionTips reopened `shouldBe` sessionTips recorded
        length <$> txFiles root `shouldReturn` 2
    it "NFR-REL-001 writes nothing when the use case refuses" $ withTempDir \root -> do
        s <- opened root
        result <- runUseCase s \_ _ -> Left NothingToRecord :: Either AppError (Committed ())
        either Just (const Nothing) result `shouldBe` Just (Refused NothingToRecord)
        txFiles root `shouldReturn` []
    it "E-STO-002 refuses to save over a book another session changed since it was opened" $ withTempDir \root -> do
        first <- opened root
        second <- opened root
        _ <- ran (runUseCase first \env st -> createBook env st createRequest)
        result <- runUseCase second \env st -> createBook env st createRequest
        case result of
            Left (NotSaved (Stale [] [_])) -> pure ()
            other -> expectationFailure ("expected a stale write, got " <> show (either Just (const Nothing) other))
        length <$> txFiles root `shouldReturn` 1
