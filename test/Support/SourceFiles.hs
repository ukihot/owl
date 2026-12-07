-- | ソースの検査に使う：フォルダの下の Haskell のファイル。
module Support.SourceFiles (haskellFiles) where

import Control.Monad (filterM)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))


haskellFiles :: FilePath -> IO [FilePath]
haskellFiles dir = do
    entries <- map (dir </>) <$> listDirectory dir
    dirs <- filterM doesDirectoryExist entries
    nested <- concat <$> mapM haskellFiles dirs
    pure (filter ((== ".hs") . takeExtension) entries <> nested)
