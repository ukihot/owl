-- | テストごとの一時ディレクトリ（終了時に削除する）。
module Support.TempDir (withTempDir) where

import Control.Exception (bracket)
import System.Directory
    ( createDirectory
    , getTemporaryDirectory
    , removeDirectoryRecursive
    )
import System.FilePath ((</>))

import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Id (Id (..))
import Owl.Infrastructure.IdGen (generateId)


withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = bracket acquire release
    where
        acquire = do
            tmp <- getTemporaryDirectory
            Id u <- generateId
            let
                dir = tmp </> ("owl-test-" <> UUID.toString u)
            createDirectory dir
            pure dir
        release = removeDirectoryRecursive
