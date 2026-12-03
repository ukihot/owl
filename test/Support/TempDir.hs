-- | テストごとの一時ディレクトリ（終了時に削除する）。
module Support.TempDir (withTempDir) where

import Control.Exception (bracket)
import Control.Monad (when)
import System.Directory
    ( createDirectory
    , doesDirectoryExist
    , getPermissions
    , getTemporaryDirectory
    , listDirectory
    , removeDirectoryRecursive
    , setOwnerWritable
    , setPermissions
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
        -- Git のオブジェクトは読み取り専用なので、書込可能にしてから削除する（Windows）
        release dir = makeWritable dir >> removeDirectoryRecursive dir
        makeWritable path = do
            isDir <- doesDirectoryExist path
            when isDir (listDirectory path >>= mapM_ (makeWritable . (path </>)))
            getPermissions path >>= setPermissions path . setOwnerWritable True
