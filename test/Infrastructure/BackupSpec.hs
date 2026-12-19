-- | バックアップと復元（設計書 9.14、NFR-BKP-001〜005、AC-091）。Git を使わない。
module Infrastructure.BackupSpec (spec) where

import Control.Exception (IOException, try)
import Data.Foldable (for_, toList)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory
    ( createDirectory
    , createFileLink
    , doesDirectoryExist
    , listDirectory
    , removeFile
    , renameFile
    )
import System.FilePath ((</>))
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS

import Domain.Book (TxHeader (..), bookEvidence)
import Domain.Evidence (findAllEvidence)
import Infrastructure.Backup
import Infrastructure.Store.Layout (StoreReason (..))
import Infrastructure.Store.Object (objectFiles)
import Infrastructure.Store.Tx (LoadReport (..), StoredBook (..), appendTx, loadBook)
import Support.History
import Support.Store (otherPeer, registerTestKeys, testKeys, testPeer)
import Support.TempDir (withTempDir)


now :: UTCTime
now = UTCTime (fromGregorian 2027 3 1) 32400


saved :: FilePath -> History -> IO ()
saved book h = do
    let
        txs = map (fmap toList) (historyTxs h)
    for_ (zip ([] : map (pure . txId . fst) txs) txs) \(tips, (x, es)) ->
        do
            if null tips then registerTestKeys (txBook x) else pure ()
            appendTx testKeys book testPeer tips x es >>= either (fail . show) (const (pure ()))


-- | 帳簿・バックアップの置き場所・復元先の親を用意し、バックアップを作る。
withBackup :: (History -> FilePath -> FilePath -> IO ()) -> IO ()
withBackup body = withTempDir \book -> withTempDir \dest -> withTempDir \parent -> do
    h <- richHistory
    saved book h
    report <- backupBook testKeys book testPeer False dest now >>= either (fail . show) pure
    body h (backupPath report) parent


returnsSatisfying :: Show a => IO a -> (a -> Bool) -> Expectation
returnsSatisfying action p = action >>= (`shouldSatisfy` p)


spec :: Spec
spec = do
    describe "BK1 AC-091 NFR-BKP-001 NFR-BKP-003 NFR-BKP-004 Git なしのバックアップと復元" $ do
        it "restores the book on a new device, replays it and confirms it matches the book at backup time" $
            withBackup \h backup parent -> do
                result <- restoreBook testKeys backup (parent </> "restored") otherPeer
                case result of
                    Right r -> do
                        restoredMatches r `shouldBe` True
                        restoredTxCount r `shouldBe` length (historyTxs h)
                        -- 新しい端末にはまだ自分の Manifest がない：Tx は次の書込で Manifest に含める
                        length (reportPending (restoredReport r)) `shouldBe` length (historyTxs h)
                        stored <- loadBook testKeys (parent </> "restored") otherPeer >>= either (fail . show) pure
                        storedState stored `shouldBe` historyState h
                    Left e -> expectationFailure (show e)
        it "verifies a backup without any key, and the backup holds no device-local data" $
            withBackup \h backup _ -> do
                verifyBackup backup `returnsSatisfying` either (const False) (> 0)
                doesDirectoryExist (backup </> ".owl") `shouldReturn` False
                (length <$> objectFiles backup) `shouldReturn` length (historyTxs h)
        it
            "NFR-BKP-002 writes a plaintext catalog with ids and hashes only, and counts the originals left out"
            $ withTempDir \book -> withTempDir \dest -> do
                h <- richHistory
                saved book h
                report <- backupBook testKeys book testPeer False dest now >>= either (fail . show) pure
                backupOriginalsLeft report `shouldBe` length (findAllEvidence (bookEvidence (historyState h)))
                backupOriginalsLeft report `shouldSatisfy` (> 0)
                catalog <- Aeson.decodeStrict <$> BS.readFile (backupManifestFile (backupPath report))
                case catalog of
                    Just (Aeson.Object o) ->
                        KeyMap.keys o
                            `shouldMatchList` ["catalog", "sealed"]
                    _ -> expectationFailure "no catalog"
        it "refuses --with-originals for the metadata-only backup format, writing nothing" $
            withTempDir \book -> withTempDir \dest -> do
                saved book =<< closingHistory
                backupBook testKeys book testPeer True dest now `shouldReturn` Left OriginalsUnsupported
                listDirectory dest `shouldReturn` []

    describe "BK2 NFR-BKP-005 既存のものを上書きしない" $ do
        it "refuses to restore into a folder that is not empty and leaves it as it was" $
            withBackup \_ backup parent -> do
                createDirectory (parent </> "busy")
                BS.writeFile (parent </> "busy" </> "keep.txt") "mine"
                restoreBook testKeys backup (parent </> "busy") otherPeer
                    `shouldReturn` Left (TargetExists (parent </> "busy"))
                listDirectory (parent </> "busy") `shouldReturn` ["keep.txt"]
        it "restores into an existing empty folder" $
            withBackup \_ backup parent -> do
                createDirectory (parent </> "empty")
                restoreBook testKeys backup (parent </> "empty") otherPeer
                    `returnsSatisfying` either (const False) restoredMatches
        it "refuses to write a second backup with the same name" $
            withTempDir \book -> withTempDir \dest -> do
                saved book =<< closingHistory
                _ <- backupBook testKeys book testPeer False dest now >>= either (fail . show) pure
                backupBook testKeys book testPeer False dest now `returnsSatisfying` \case
                    Left (TargetExists _) -> True
                    _ -> False

    describe "BK3 NFR-BKP-004 壊れたバックアップを復元しない" $ do
        let
            damaged
                :: (FilePath -> FilePath -> IO ()) -> (FilePath -> FilePath -> [BackupDamage] -> Bool) -> IO ()
            damaged change check = withBackup \_ backup parent -> do
                files <- map snd <$> objectFiles backup
                case files of
                    f : _ -> do
                        change backup f
                        verifyBackup backup `returnsSatisfying` \case
                            Left (BackupDamaged ds) -> check backup f ds
                            _ -> False
                        restoreBook testKeys backup (parent </> "restored") otherPeer
                            `returnsSatisfying` either (const True) (const False)
                        doesDirectoryExist (parent </> "restored") `shouldReturn` False
                    [] -> expectationFailure "no objects"
        it "detects an altered object" $
            damaged (\_ f -> BS.appendFile f "x") \_ f ds -> AlteredFile f `elem` ds
        it "detects a missing object" $
            damaged (\_ f -> removeFile f) \_ f ds -> MissingFile f `elem` ds
        it "detects an object that is not in the catalog" $
            damaged (\_ f -> BS.readFile f >>= BS.writeFile (f <> "x.owl")) \_ f ds -> UnlistedFile (f <> "x.owl") `elem` ds
        it "does not follow a link that replaces an object, even to identical bytes outside the backup" $
            withBackup \_ backup parent -> do
                files <- map snd <$> objectFiles backup
                case files of
                    f : _ -> do
                        let
                            outside = parent </> "outside.owl"
                        renameFile f outside
                        made <- try @IOException (createFileLink outside f)
                        case made of
                            -- Windows で権限がなくリンクを作れない環境
                            Left _ -> pendingWith "cannot create a symbolic link here"
                            Right () -> do
                                verifyBackup backup `returnsSatisfying` \case
                                    Left (BackupDamaged ds) -> LinkedFile f `elem` ds
                                    _ -> False
                                restoreBook testKeys backup (parent </> "restored") otherPeer
                                    `returnsSatisfying` either (const True) (const False)
                    [] -> expectationFailure "no objects"
        it "NFR-BKP-004 names a missing catalog instead of showing the OS error" $
            withTempDir \dir ->
                verifyBackup dir `shouldReturn` Left (NotABackup dir BackupManifestMissing)
        it "refuses a folder without a catalog" $
            withBackup \_ backup parent -> do
                removeFile (backupManifestFile backup)
                restoreBook testKeys backup (parent </> "restored") otherPeer `returnsSatisfying` \case
                    Left (NotABackup _ _) -> True
                    _ -> False

    describe "BK4 検証に通らない帳簿はバックアップしない" $ do
        it "refuses a folder that is not a book and a book that cannot be read" $
            withTempDir \book -> withTempDir \dest -> do
                backupBook testKeys book testPeer False dest now `shouldReturn` Left (NotABook book)
                saved book =<< closingHistory
                files <- map snd <$> objectFiles book
                for_ (take 1 files) \f -> BS.writeFile f "broken"
                backupBook testKeys book testPeer False dest now `returnsSatisfying` \case
                    Left (BackupStore _) -> True
                    _ -> False
                listDirectory dest `shouldReturn` []
