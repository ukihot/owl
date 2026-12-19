-- | 読込・再生して検証した開発形式を、新しい正本へ移す（9.16）。
module Infrastructure.Store.Migration (migrateBook) where

import Control.Exception (bracketOnError, mask_, onException)
import Control.Monad (foldM, forM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.Bifunctor (first)
import Data.List (sort)
import Data.UUID.Types (UUID)
import System.Directory
    ( createDirectory
    , doesPathExist
    , listDirectory
    , pathIsSymbolicLink
    , removeDirectory
    , renameDirectory
    , renameFile
    )
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Shared.Check (checkStatus, isBlocking)
import Domain.Shared.Digest (sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec
    ( TxBody (..)
    , canonicalJson
    , decodeDevelopmentTx
    , decodeTxBody
    , encodeTxBody
    , recordMigration
    )
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Crypto.Recovery (RecoveryCode)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity (identityFile, loadBookFormat)
import Infrastructure.Store.Initialize (initializeBookAs)
import Infrastructure.Store.Layout
import Infrastructure.Store.Tx

import Domain.Book qualified as Book
import Infrastructure.Crypto.Envelope qualified as Envelope


migrateBook
    :: KeyStore -> FilePath -> UUID -> Bool -> (RecoveryCode -> IO Bool) -> IO (Either StoreError Int)
migrateBook keys root peer dry confirm = guarded $ withLock root peer $ runExceptT do
    let
        source = root </> "tx"
        archive = root </> ".migrated-v1"
    seen <- liftIO (traverse doesPathExist [storeDir root, archive])
    when (or seen) (throwError (StoreFailed MigrationDestinationExists))
    sourceFormat <- ExceptT (loadBookFormat root)
    case sourceFormat of
        Just format | format /= 1 -> throwError (UnsupportedFormat (identityFile root) format)
        _ -> pure ()
    evidence <- liftIO (doesPathExist (root </> "evidence" </> "sha256"))
    when evidence (throwError (StoreFailed MigrationEvidenceUnsupported))
    files <- liftIO (legacyFiles source 2)
    rows <- forM (sort files) \file -> do
        bytes <- liftIO (readStrict file)
        (header, events) <-
            ExceptT (pure (first (Unreadable file) (decodeDevelopmentTx (LBS.fromStrict bytes))))
        let
            Id tx = Book.txId header
        unless
            (takeFileName file == UUID.toString tx <> ".json")
            (throwError (Unreadable file "Tx ID がファイル名と違う"))
        pure (header, events, sha256 bytes)
    lineage <- ExceptT (pure (first StoreLineage (Book.linearize [header | (header, _, _) <- rows])))
    let
        table = Map.fromList [(Book.txId header, (events, digest)) | (header, events, digest) <- rows]
    before <-
        foldM
            ( \state header -> do
                (events, _) <- lookupTx table header
                ExceptT (pure (first StoreReplay (Book.replayTransaction header events state)))
            )
            Book.emptyBookState
            (Book.lineageOrder lineage)
    unless (all (not . isBlocking . checkStatus) (Book.checkBook Book.emptyCheckInputs before)) $
        throwError (StoreFailed MigrationSourceCheckFailed)
    if dry
        then do
            key <- liftIO (getRandomBytes 32)
            secret <- liftIO Ed.generateSecretKey
            ids <- liftIO newIdSupply
            (_, after) <-
                foldM
                    (roundTrip table key secret ids)
                    (Map.empty, Book.emptyBookState)
                    (zip [0 ..] (Book.lineageOrder lineage))
            unless (after == before) (throwError (StoreFailed MigrationTrialMismatch))
            pure (length rows)
        else do
            header <- case Book.lineageOrder lineage of
                h : _ -> pure h
                [] -> throwError (StoreFailed MigrationNoTransactions)
            let
                Id repository = Book.txBook header
            ident <- liftIO (($ 0) <$> newIdSupply)
            let
                stage = takeDirectory (lockDir root) </> ("migrate-" <> UUID.toString ident)
            liftIO (createDirectory stage)
            ExceptT (initializeBookAs keys stage repository peer confirm)
            _ <-
                foldM
                    ( \tips tx -> do
                        (events, digest) <- lookupTx table tx
                        _ <- ExceptT (appendMigratedTx keys (Just digest) stage peer tips tx events [])
                        let
                            parents = Book.txParents (Book.txLink tx)
                        pure (Book.txId tx : filter (`notElem` parents) tips)
                    )
                    []
                    (Book.lineageOrder lineage)
            after <- ExceptT (loadBook keys stage peer)
            unless
                ( storedState after == before
                    && length rows == Map.size (storedTxs after)
                    && null (reportProblems (storedReport after))
                )
                $ throwError (StoreFailed MigrationMismatch)
            let
                commit = do
                    renameDirectory (storeDir stage) (storeDir root)
                    renameFile (identityFile stage) (identityFile root)
                        `onException` renameDirectory (storeDir root) (storeDir stage)
                preserveIdentity = when (sourceFormat == Just 1) (renameFile (identityFile root) (identityFile archive))
                restoreIdentity = when (sourceFormat == Just 1) (renameFile (identityFile archive) (identityFile root))
            liftIO $
                mask_ $
                    bracketOnError (createDirectory archive) (const (removeDirectory archive)) \_ -> do
                        renameDirectory source (archive </> "tx")
                        (preserveIdentity >> (commit `onException` restoreIdentity))
                            `onException` renameDirectory (archive </> "tx") source
            pure (length rows)
    where
        roundTrip table key secret ids (digests, state) (n, header) = do
            (events, digest) <- lookupTx table header
            value <-
                either
                    (const (throwError (StoreFailed MigrationParentMissing)))
                    pure
                    (encodeTxBody (`Map.lookup` digests) peer (Epoch 1) header events)
            let
                body = recordMigration (Just digest) value
                object = ids n
                Id repository = Book.txBook header
                inspect bytes = do
                    (_, _, verify) <- Envelope.authenticateObject repository (Just object) key bytes
                    (kind, v) <- verify (Ed.toPublic secret)
                    unless (kind == "Tx") (Left "移行先に Tx 以外のオブジェクトがあります")
                    decodeTxBody v
            bytes <-
                ExceptT
                    ( fmap
                        (first (StoreFailed . detailReason))
                        (Envelope.encryptObject (Envelope.Header object repository 1) key secret "Tx" body)
                    )
            tx <- ExceptT (pure (first (StoreFailed . detailReason) (inspect bytes)))
            next <-
                ExceptT (pure (first StoreReplay (Book.replayTransaction (bodyHeader tx) (bodyEvents tx) state)))
            pure (Map.insert (Book.txId header) (sha256 (LBS.toStrict (canonicalJson body))) digests, next)
        lookupTx table header = maybe (throwError (StoreFailed MigrationTxMissing)) pure (Map.lookup (Book.txId header) table)


legacyFiles :: FilePath -> Int -> IO [FilePath]
legacyFiles path depth = do
    linked <- pathIsSymbolicLink path
    when linked (fail "移行元にシンボリックリンクがあります")
    entries <- map (path </>) <$> listDirectory path
    if depth == 0
        then forM [file | file <- entries, takeExtension file == ".json"] \file -> do
            isLink <- pathIsSymbolicLink file
            when isLink (fail "移行元にシンボリックリンクがあります")
            pure file
        else concat <$> traverse (\dir -> legacyFiles dir (depth - 1)) entries
