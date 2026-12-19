{- | 外部形式への出力の入口（@owl export@、設計書 10.4）。

実帳簿を開いてファイルへ書き、既存ファイルへの上書きと帳簿フォルダの中への
書込を拒否し、期間の指定で絞れることを検証する。
-}
module Interface.Controller.Export.ExportSpec (spec) where

import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language (Japanese))
import Interface.Cli (ExportAction (..), ExportKindInput (..))
import Interface.Controller.Export.Export (runExport)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Query.Export (ExportFormat (..))
import Support.AppFixtures (createRequest, purchase)
import Support.Store (testKeys, testPeer)
import Support.TempDir (withTempDir)


expectRight :: Show e => IO (Either e a) -> IO a
expectRight action = action >>= either (fail . show) pure


journalAction :: FilePath -> ExportAction
journalAction out =
    ExportAction {
        exportKind = ExportJournal
        , exportTarget = Nothing
        , exportFormat = ExportCsv
        , exportOut = Just out
        , exportPeriod = Nothing
        , exportFrom = Nothing
        , exportTo = Nothing
        , exportAt = Nothing
        , exportAccount = Nothing
        , exportCounterparty = Nothing
        }


withBook :: (FilePath -> IO a) -> IO a
withBook run = withTempDir \dir -> do
    let
        root = dir </> "book"
    createDirectory root
    blank <- expectRight (openBook testKeys testPeer (declaredUser "owner") root)
    code <- newRecoveryCode
    initial <- expectRight (prepareBook blank code)
    (created, _) <- expectRight (runUseCase initial \env st -> createBook env st createRequest)
    _ <- expectRight (runUseCase created \env st -> recordTransaction env st purchase)
    run dir


spec :: Spec
spec = describe "runExport" do
    it "FR-EXP-002 writes journal CSV outside the book and refuses to overwrite it" $
        withBook \dir -> do
            let
                root = dir </> "book"
                out = dir </> "journal.csv"
            first <- runExport Japanese testKeys testPeer root (journalAction out)
            outcomeExit first `shouldBe` 0
            bytes <- BS.readFile out
            let
                text = TE.decodeUtf8 bytes
            text `shouldSatisfy` T.isInfixOf "正本ではありません"
            text `shouldSatisfy` T.isInfixOf "journal_id,line_no,accounting_date"
            text `shouldSatisfy` T.isInfixOf "機材の購入"
            BS.isInfixOf "\r" bytes `shouldBe` False
            second <- runExport Japanese testKeys testPeer root (journalAction out)
            outcomeExit second `shouldBe` 4
            BS.readFile out `shouldReturn` bytes
    it "refuses to write inside the book and reports an unknown period" $
        withBook \dir -> do
            let
                root = dir </> "book"
            inside <- runExport Japanese testKeys testPeer root (journalAction (root </> "journal.csv"))
            outcomeExit inside `shouldBe` 4
            unknown <-
                runExport
                    Japanese
                    testKeys
                    testPeer
                    root
                    (journalAction (dir </> "x.csv")) {exportPeriod = Just "2027-02"}
            -- 2027-02 は会計年度内なので成功する。範囲外の期間は拒否する
            outcomeExit unknown `shouldBe` 0
            outside <-
                runExport
                    Japanese
                    testKeys
                    testPeer
                    root
                    (journalAction (dir </> "y.csv")) {exportPeriod = Just "2030-02"}
            outcomeExit outside `shouldBe` 2
