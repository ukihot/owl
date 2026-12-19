{-# LANGUAGE OverloadedRecordDot #-}

module Infrastructure.OriginalsSpec (spec) where

import Data.Bits (xor)
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Data.Time.Clock (getCurrentTime)
import System.Directory (listDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Csv qualified as Csv
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Domain.Book (bookPreservation, bookStorage)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Money (Currency (..), Money (..))
import Infrastructure.OpenBook
import Infrastructure.Storage.Local (requireOperation)
import Interface.Catalog.Language (Language (Japanese))
import Interface.Presenter.Evidence.Search (presentOriginal)
import Support.AppFixtures (createRequest)
import Support.Store (memoryKeyStore, storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P
import Domain.Storage qualified as S


expectRight :: Show e => IO (Either e a) -> IO a
expectRight action = action >>= either (fail . show) pure


data Fixture = Fixture {
    root :: FilePath
    , disk :: FilePath
    , book :: OpenBook
    , evidence :: E.EvidenceId
    , recovery :: RecoveryCode
    }


day :: Day
day = fromGregorian 2026 2 28


amount :: Integer
amount = 10 ^ (24 :: Int)


fields :: E.DocumentFields
fields =
    E.noDocumentFields {
        E.dfTransactionDate = Just day
        , E.dfAmount = Just (Money JPY amount)
        , E.dfCounterpartyName = Just "Example, Inc."
        }


query :: Search
query = Search (Just day) (Just day) (Just amount) (Just amount) (Just "EXAMPLE")


reopen :: FilePath -> IO OpenBook
reopen dir = expectRight (openBook testKeys testPeer (declaredUser "owner") dir)


withOriginal :: ActionWith Fixture -> IO ()
withOriginal run = withTempDir \dir -> do
    blank <- reopen dir
    code <- newRecoveryCode
    initial <- expectRight (prepareBook blank code)
    (created, _) <- expectRight (runUseCase initial \env st -> createBook env st createRequest)
    let
        file = dir </> "input.pdf"
        storage = dir </> "disk"
    BS.writeFile file "PDF bytes"
    (saved, key) <- expectRight (importOriginal created storage file fields)
    run (Fixture dir storage saved key code)


original :: FilePath -> IO FilePath
original dir = do
    names <- listDirectory dir
    case names of
        [name] -> pure (dir </> name)
        _ -> fail ("Expected one original, found " <> show names)


locations :: Fixture -> OpenBook -> [S.StorageLocation]
locations f session = S.findActiveLocationsOf f.evidence (bookStorage session.openedState)


measures :: Fixture -> IO [P.MeasureKind]
measures f = do
    saved <- reopen f.root
    pure (map P.recordMeasure (P.findRecordsOf f.evidence (bookPreservation saved.openedState)))


indexPath :: Fixture -> FilePath
indexPath f = f.root </> ".owl" </> "cache" </> "index.sqlite"


spec :: Spec
spec = around withOriginal $ describe "electronic originals" do
    describe "local provider" do
        it "FR-STG-001 registers a second disk and refuses the same identity twice" \f -> do
            let
                external = f.root </> "external"
            (saved, _) <- expectRight (registerDisk f.book S.ExternalDisk external)
            providers <- reopen f.root
            length (S.findAllStorage (bookStorage providers.openedState)) `shouldBe` 2
            duplicate <- registerDisk saved S.LocalFilesystem external
            isLeft duplicate `shouldBe` True
            storedTxCount f.root `shouldReturn` 3
        for_ [S.DeleteObject, S.MoveObject, S.CheckRetention] \op ->
            it ("ST2 rejects " <> show op) \_ -> do
                requireOperation op `shouldBe` Left (UnsupportedOperation op)
    describe "importOriginal" do
        it "FR-STG-003 persists a dated verification in the acquisition Tx" \f -> do
            storedTxCount f.root `shouldReturn` 2
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            path <- original f.disk
            BS.readFile (f.root </> "input.pdf") `shouldReturn` "PDF bytes"
            BS.readFile path `shouldReturn` "PDF bytes"
            case locations f saved of
                [location] | [v] <- S.locationVerifications location -> do
                    S.verificationResult v `shouldBe` S.Passed
                    S.lastVerifiedAt location `shouldBe` Just (S.verifiedAt v)
                    S.currentObservation location
                        `shouldBe` Just (S.Observation S.Verified (S.verifiedAt v) (S.FromVerification (S.verificationId v)))
                _ -> expectationFailure "Expected one verified location"
        it "NFR-REL-001 leaves no partial registration or copy on duplicate import" \f -> do
            previousFiles <- listDirectory f.disk
            result <- importOriginal f.book f.disk (f.root </> "input.pdf") fields
            isLeft result `shouldBe` True
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            storedTxCount f.root `shouldReturn` 2
            listDirectory f.disk `shouldReturn` previousFiles
        it "NFR-REL-001 commits nothing when writing to the provider fails" \f -> do
            let
                source = f.root </> "second"
            BS.writeFile source "other"
            result <- importOriginal f.book (f.root </> "input.pdf") source fields
            isLeft result `shouldBe` True
            saved <- reopen f.root
            saved.openedState `shouldBe` f.book.openedState
            storedTxCount f.root `shouldReturn` 2
        it "CHK-STG-03 keeps a stale write out of the book and reuses the orphan" \f -> do
            let
                source = f.root </> "second.pdf"
            BS.writeFile source "new bytes"
            (current, _) <- expectRight (verifyOriginals f.book f.disk)
            result <- importOriginal f.book f.disk source fields
            case result of
                Left (CommitFailed (NotSaved (Stale _ _))) -> pure ()
                _ -> expectationFailure "Expected stale commit"
            saved <- reopen f.root
            saved.openedState `shouldBe` current.openedState
            unused <- expectRight (checkOriginals saved f.disk)
            length unused `shouldBe` 1
            (recovered, key) <- expectRight (importOriginal saved f.disk source fields)
            map fst unused `shouldBe` [key]
            checkOriginals recovered f.disk `shouldReturn` Right []
    describe "searchOriginals" do
        it "AC-078 shows the Japanese name and marks a missing assessment for review" \f -> do
            let
                file = f.root </> "japanese.pdf"
                name = "株式会社サンプル"
            BS.writeFile file "Japanese invoice"
            (saved, key) <-
                expectRight (importOriginal f.book f.disk file fields {E.dfCounterpartyName = Just name})
            now <- getCurrentTime
            let
                output = T.unlines (presentOriginal Japanese now saved.openedState key)
            output `shouldSatisfy` T.isInfixOf name
            output `shouldSatisfy` T.isInfixOf "要確認"
            output `shouldSatisfy` (not . T.isInfixOf "LocalFilesystem")
            output `shouldSatisfy` (not . T.isInfixOf "ListObjects")
            output `shouldSatisfy` (not . T.isInfixOf "Unconfirmed")
        it "AC-078 combines inclusive bounds and case-folded names" \f -> do
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
        for_
            [ ("amount upper", Search Nothing Nothing Nothing (Just (amount - 1)) Nothing)
            , ("amount lower", Search Nothing Nothing (Just (amount + 1)) Nothing Nothing)
            , ("date lower", Search (Just (addDays 1 day)) Nothing Nothing Nothing Nothing)
            , ("date upper", Search Nothing (Just (addDays (-1) day)) Nothing Nothing Nothing)
            , ("counterparty", Search Nothing Nothing Nothing Nothing (Just "other"))
            ]
            \(field, criteria) ->
                it ("AC-078 excludes nonmatching " <> field) \f -> do
                    searchOriginals f.book criteria `shouldReturn` (Rebuilt, [])
        it "NFR-PRF-008 applies new transactions and discards an index ahead of the book" \f -> do
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
            let
                path = f.root </> "next.pdf"
            BS.writeFile path "second original"
            (next, key) <- expectRight (importOriginal f.book f.disk path fields)
            (status, keys) <- searchOriginals next query
            status `shouldBe` Refreshed
            keys `shouldMatchList` [f.evidence, key]
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
        it "NFR-SEC-008 searches in memory when the data key is unavailable" \f -> do
            keys <- memoryKeyStore
            let
                locked = f.book {openedKeys = keys}
            searchOriginals locked query `shouldReturn` (Unavailable, [f.evidence])
        it "NFR-PRF-008 reuses the current index" \f -> do
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
            saved <- reopen f.root
            searchOriginals saved query `shouldReturn` (CurrentIndex, [f.evidence])
        it "NFR-SEC-008 exposes no plaintext SQLite header or counterparty" \f -> do
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
            bytes <- BS.readFile (indexPath f)
            filter (`BS.isInfixOf` bytes) ["Example", "example", "SQLite format"] `shouldBe` []
        it "NFR-SEC-008 rebuilds after a single bit changes without truncation" \f -> do
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
            bytes <- BS.readFile (indexPath f)
            case BS.unsnoc bytes of
                Nothing -> expectationFailure "Empty encrypted index"
                Just (prefix, lastByte) -> BS.writeFile (indexPath f) (BS.snoc prefix (lastByte `xor` 1))
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
        it "DEC-029 rebuilds from the canonical book after deletion" \f -> do
            searchOriginals f.book query `shouldReturn` (Rebuilt, [f.evidence])
            removeFile (indexPath f)
            saved <- reopen f.root
            searchOriginals saved query `shouldReturn` (Rebuilt, [f.evidence])
    describe "verifyOriginals" do
        it "ST4 authenticates the registered locator after key rotation" \f -> do
            rotateBookKeys testKeys f.root testPeer f.recovery `shouldReturn` Right 2
            saved <- reopen f.root
            (_, results) <- expectRight (verifyOriginals saved f.disk)
            results `shouldBe` [S.Passed]
        it "ST4 records corruption, absence and recovery separately" \f -> do
            path <- original f.disk
            BS.writeFile path "tampered"
            (corrupt, failed) <- expectRight (verifyOriginals f.book f.disk)
            failed `shouldBe` [S.Failed S.HashMismatch]
            removeFile path
            (absent, missing) <- expectRight (verifyOriginals corrupt f.disk)
            missing `shouldBe` [S.Failed S.ObjectNotFound]
            BS.writeFile path "PDF bytes"
            (recovered, passed) <- expectRight (verifyOriginals absent f.disk)
            passed `shouldBe` [S.Passed]
            let
                history = concatMap S.locationVerifications (locations f recovered)
                resultsFor kind = [S.verificationResult check | check <- history, S.verificationKind check == kind]
            resultsFor S.ContentHashVerified
                `shouldBe` [S.Passed, S.Failed S.ObjectNotFound, S.Failed S.HashMismatch, S.Passed]
            resultsFor S.StorageObjectExists `shouldBe` [S.Passed, S.Failed S.ObjectNotFound, S.Passed]
            resultsFor S.StorageObjectReadable `shouldBe` [S.Passed, S.Failed S.ObjectNotFound, S.Passed]
        it "ST4 distinguishes an unreachable disk from a missing object" \f -> do
            (_, results) <- expectRight (verifyOriginals f.book (f.root </> "offline"))
            results `shouldBe` [S.Failed S.StorageUnreachable]
    describe "exportOriginals" do
        it "FR-INS-004 refuses to overwrite an existing destination" \f -> do
            result <- exportOriginals f.book f.disk day day f.root
            isLeft result `shouldBe` True
            storedTxCount f.root `shouldReturn` 2
        it "FR-INS-004 never copies a corrupted original" \f -> do
            path <- original f.disk
            BS.writeFile path "corrupt"
            let
                out = f.root </> "output"
            (_, results) <- expectRight (exportOriginals f.book f.disk day day out)
            results `shouldBe` [S.Failed S.HashMismatch]
            listDirectory (out </> "originals") `shouldReturn` []
        it "FR-INS-001 excludes originals outside the requested period" \f -> do
            let
                out = f.root </> "empty"
            (_, results) <- expectRight (exportOriginals f.book f.disk (addDays 1 day) (addDays 2 day) out)
            results `shouldBe` []
            listDirectory (out </> "originals") `shouldReturn` []
            storedTxCount f.root `shouldReturn` 2
        it "AC-079 verifies originals, round-trips CSV and persists the measure" \f -> do
            let
                out = f.root </> "out"
            (_, results) <- expectRight (exportOriginals f.book f.disk day day out)
            results `shouldBe` [S.Passed]
            path <- original (out </> "originals")
            BS.readFile path `shouldReturn` "PDF bytes"
            csv <- LBS.readFile (out </> "index.csv")
            case fmap toList (Csv.decode Csv.HasHeader csv) of
                Right [row] -> (row :: [BS.ByteString]) `shouldContain` ["Example, Inc."]
                _ -> expectationFailure "Expected one CSV data row"
            recorded <- measures f
            recorded `shouldContain` [P.ExportedForInspection]
            -- FR-INS-005: 同じフォルダに完全版の区画（会計記録・判定・訂正・監査の証跡）
            complete <- BS.readFile (out </> "complete.json")
            complete `shouldSatisfy` BS.isInfixOf "\"kind\": \"inspection\""
            complete `shouldSatisfy` BS.isInfixOf "\"audit_trail\""
            complete `shouldSatisfy` BS.isInfixOf "\"needs_review\""
            complete `shouldSatisfy` BS.isInfixOf "\"encrypted\": false"
        it "FR-INS-004 lists missing originals without recording success" \f -> do
            path <- original f.disk
            removeFile path
            let
                out = f.root </> "out"
            (_, results) <- expectRight (exportOriginals f.book f.disk day day out)
            results `shouldBe` [S.Failed S.ObjectNotFound]
            csv <- BS.readFile (out </> "index.csv")
            csv `shouldSatisfy` BS.isInfixOf "ObjectNotFound"
            recorded <- measures f
            recorded `shouldNotContain` [P.ExportedForInspection]
