{-# LANGUAGE OverloadedRecordDot #-}

{- | Phase 13 の結合：NAS 登録・取込・検証、S3 互換への暗号化複製と検証、
hushway の走査と Discovery Lease による所在の記録。
実 NAS・実 S3・実 LAN は使わず、フォルダ・疑似 S3 サーバー・ローカルの hushway で確かめる。
-}
module Infrastructure.Storage.Phase13Spec (spec) where

import Data.IORef (readIORef)
import Data.Time.Calendar (fromGregorian)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Domain.Book (bookStorage)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Money (Currency (..), Money (..))
import Infrastructure.OpenBook
import Support.AppFixtures (createRequest)
import Support.FakeS3 (fakeS3Supported, withFakeS3)
import Support.Platform (hushwayExecutable)
import Support.Store (memoryKeyStore, testPeer)
import Support.TempDir (withTempDir)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


expectRight :: Show e => IO (Either e a) -> IO a
expectRight action = action >>= either (fail . show) pure


fields :: E.DocumentFields
fields =
    E.noDocumentFields {
        E.dfTransactionDate = Just (fromGregorian 2026 2 28)
        , E.dfAmount = Just (Money JPY 12800)
        , E.dfCounterpartyName = Just "Example, Inc."
        }


data Fixture = Fixture {
    root :: FilePath
    , keys :: KeyStore
    , book :: OpenBook
    }


withBook :: (Fixture -> IO ()) -> IO ()
withBook run = withTempDir \dir -> do
    keys <- memoryKeyStore
    blank <- expectRight (openBook keys testPeer (declaredUser "owner") dir)
    code <- newRecoveryCode
    initial <- expectRight (prepareBook blank code)
    (created, _) <- expectRight (runUseCase initial \env st -> createBook env st createRequest)
    run (Fixture dir keys created)


reopen :: Fixture -> IO OpenBook
reopen f = expectRight (openBook f.keys testPeer (declaredUser "owner") f.root)


importBytes :: Fixture -> OpenBook -> FilePath -> BS.ByteString -> IO (OpenBook, E.EvidenceId)
importBytes f book disk bytes = do
    let
        file = f.root </> "input.pdf"
    BS.writeFile file bytes
    expectRight (importOriginal book disk file fields)


locationsOf :: OpenBook -> E.EvidenceId -> [S.StorageLocation]
locationsOf book evidence =
    S.findActiveLocationsOf evidence (bookStorage book.openedState)


spec :: Spec
spec = describe "Phase 13 storage providers" $ do
    it "NAS: registers, imports into the mount as NAS, and verifies by marker" $ withBook \f -> do
        let
            mount = f.root </> "nas-mount"
        createDirectoryIfMissing True mount
        (book, storageId) <-
            expectRight (registerNas f.book Smb "nas.example" "evidence" mount)
        (saved, evidence) <- importBytes f book mount "NAS invoice"
        case locationsOf saved evidence of
            [location] ->
                S.locationStorage (S.locationInput location) `shouldBe` storageId
            other -> expectationFailure ("expected one NAS location, got " <> show (length other))
        (verified, results) <-
            expectRight (verifySelected saved mount Nothing (Just storageId) (\_ _ -> pure ()))
        results `shouldBe` [S.Passed]
        -- マーカーを消すと到達不能として記録され、成功にはならない
        names <- listDirectory mount
        BS.writeFile (mount </> ".owl-storage-id") "someone-else"
        (_saved2, results2) <-
            expectRight (verifySelected verified mount Nothing (Just storageId) (\_ _ -> pure ()))
        results2 `shouldBe` [S.Failed S.StorageUnreachable]
        length names `shouldSatisfy` (>= 2)
    it "NAS: an unmounted folder is refused and not created" $ withBook \f -> do
        let
            mount = f.root </> "not-mounted"
        result <- registerNas f.book Nfs "nas.example" "evidence" mount
        either (const True) (const False) result `shouldBe` True
        listDirectory f.root >>= (`shouldNotContain` ["not-mounted"])
    it "S3: registers, puts encrypted, verifies, and keeps credentials out of the book" $
        if not fakeS3Supported
            then pendingWith "S3 transport is not supported on this platform yet"
            else withBook \f -> withFakeS3 \port objects -> do
                let
                    disk = f.root </> "disk"
                (book, evidence) <- importBytes f f.book disk "S3 invoice bytes"
                config <- case mkS3Config
                    ("http://127.0.0.1:" <> T.show port)
                    "us-east-1"
                    "bucket"
                    "owl/" of
                    Right c -> pure c
                    Left e -> fail (T.unpack e)
                (registered, storageId) <-
                    expectRight
                        ( registerS3
                            book
                            config
                            (S3Credentials "AKIDEXAMPLE" (BA.pack (BS.unpack "secret-example")))
                        )
                saved <- expectRight (putOriginalToS3 registered disk evidence storageId)
                stored <- readIORef objects
                case Map.elems stored of
                    [body] -> do
                        body `shouldNotSatisfy` BS.isInfixOf "S3 invoice"
                        BS.take 8 body `shouldBe` "OWLSEAL1"
                    other -> expectationFailure ("expected one object, got " <> show (length other))
                (_verified, results) <-
                    expectRight
                        (verifySelected saved disk Nothing (Just storageId) (\_ _ -> pure ()))
                results `shouldBe` [S.Passed]
                -- 認証情報は帳簿のファイルに現れない
                files <- listDirectory (f.root </> ".owl" </> "state")
                contents <- traverse (\name -> BS.readFile (f.root </> ".owl" </> "state" </> name)) files
                contents `shouldSatisfy` all (not . BS.isInfixOf "secret-example")

    it "scan: hushway finds the original under a lease and records the location" $ withBook \f -> do
        exe <- hushwayExecutable
        let
            mount = f.root </> "nas-mount"
            disk = f.root </> "disk"
        createDirectoryIfMissing True mount
        (book, storageId) <-
            expectRight (registerNas f.book Smb "nas.example" "evidence" mount)
        (saved, evidence) <- importBytes f book disk "scan me please"
        (saved2, evidence2) <- importBytes f saved disk "second invoice"
        -- 原本を NAS 側にも置く（名前は問わない。全体のハッシュで特定する）
        createDirectoryIfMissing True (mount </> "sub")
        BS.writeFile (mount </> "sub" </> "copy-of-invoice.bin") "scan me please"
        BS.writeFile (mount </> "another.bin") "second invoice"
        BS.writeFile (mount </> "unrelated.bin") "something else"
        report <- expectRight (scanOriginals exe f.keys testPeer saved2 storageId mount False)
        scanOutcome report `shouldBe` ScannedUnderLease
        scanCandidates report `shouldBe` 3
        map fst (scanIdentified report) `shouldMatchList` [evidence, evidence2]
        scanRecorded report `shouldBe` 2
        reopened <- reopen f
        length (locationsOf reopened evidence) `shouldBe` 2
        length (locationsOf reopened evidence2) `shouldBe` 2
        -- 発見した所在（正規名でない場所）も検証で読める
        (_verified, results) <-
            expectRight (verifySelected reopened mount Nothing (Just storageId) (\_ _ -> pure ()))
        results `shouldBe` [S.Passed, S.Passed]
        -- 二度目は所在が増えない
        report2 <- expectRight (scanOriginals exe f.keys testPeer reopened storageId mount True)
        scanRecorded report2 `shouldBe` 0
