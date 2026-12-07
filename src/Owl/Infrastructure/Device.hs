{- | 端末の Peer ID（設計書 9.9.4）。端末ごとに一度だけ作る UUIDv7 で、秘密ではない。

他の端末はこの ID で端末を識別するので、読めないときに黙って作り直さない（'DeviceIdUnreadable'）。
-}
module Owl.Infrastructure.Device
    ( DeviceError (..)
    , deviceFile
    , loadPeerId
    )
where

import Control.Exception (IOException, try)
import Data.UUID.Types (UUID)
import System.Directory
    ( XdgDirectory (..)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    , renameFile
    )
import System.FilePath (takeDirectory, (</>))

import Data.UUID.Types qualified as UUID

import Owl.Infrastructure.IdGen (newIdSupply)


data DeviceError
    = DeviceIdUnreadable FilePath
    | DeviceIdNotSaved FilePath
    deriving stock (Eq, Show)


-- | 利用者のデータのフォルダの @owl/device-id@。
deviceFile :: IO FilePath
deviceFile = (</> "device-id") <$> getXdgDirectory XdgData "owl"


-- | 保存した Peer ID。まだなければ作って保存する。
loadPeerId :: FilePath -> IO (Either DeviceError UUID)
loadPeerId file = do
    exists <- doesFileExist file
    if exists
        then do
            contents <- try @IOException (readFile' file)
            pure case contents of
                Right text | [line] <- lines text, Just peer <- UUID.fromString line -> Right peer
                _ -> Left (DeviceIdUnreadable file)
        else do
            peer <- ($ 0) <$> newIdSupply
            written <- try @IOException do
                createDirectoryIfMissing True (takeDirectory file)
                writeFile temporary (UUID.toString peer <> "\n")
                renameFile temporary file
            pure (either (const (Left (DeviceIdNotSaved file))) (const (Right peer)) written)
    where
        temporary = file <> ".tmp"
        readFile' path = readFile path >>= \t -> length t `seq` pure t
