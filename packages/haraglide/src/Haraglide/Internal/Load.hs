{- |
Module      : Haraglide.Internal.Load
Description : Reading message definition files, with translator-facing errors.

The most fundamental failure — the JSON file is not there — must not
surface as a raw @IOException@. Errors name the locale, the exact path
that was searched, and what to check, so a translator or a developer
with a typo in 'Haraglide.TH.Settings' can fix it without reading
Haskell.
-}
module Haraglide.Internal.Load
    ( catalogPath
    , readCatalogFile
    , renderReadError
    )
where

import Control.Exception (try)
import Data.ByteString (ByteString)
import Data.Text (Text)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString, isDoesNotExistError)

import Data.ByteString qualified as BS
import Data.Text qualified as T


{- | The path of a locale's message definitions:
@<directory>\/<locale>.json@. The locale becomes a file name, so an
empty locale or one containing path separators is rejected here
rather than silently reading some other file.
-}
catalogPath :: FilePath -> Text -> Either String FilePath
catalogPath directory locale
    | T.null locale =
        Left
            "haraglide: the locale is empty; \
            \set settingsLocale and settingsBaseLocale to a locale tag \
            \such as \"en\" or \"ja\""
    | T.any (\c -> c == '/' || c == '\\' || c == '\0') locale
        || locale == ".."
        || locale == "." =
        Left
            ( "haraglide: locale \""
                <> T.unpack locale
                <> "\" cannot be used as a file name; \
                   \locales look like \"en\", \"ja\", or \"zh-Hant-TW\" \
                   \(the file is <settingsDirectory>/<locale>.json)"
            )
    | otherwise = Right (directory </> T.unpack locale <> ".json")


{- | Read a locale's message definitions. Failures are rendered by
'renderReadError', never thrown.
-}
readCatalogFile :: Text -> FilePath -> IO (Either String ByteString)
readCatalogFile locale path =
    either (Left . renderReadError locale path) Right
        <$> try (BS.readFile path)


{- | Render a file-reading failure: which locale, which path was
searched, and what to do about it.
-}
renderReadError :: Text -> FilePath -> IOError -> String
renderReadError locale path err
    | isDoesNotExistError err =
        unlines
            [ "haraglide: cannot find message definitions for locale \""
                <> T.unpack locale
                <> "\""
            , "  looked for: " <> path
            , "  Create that file, or check settingsDirectory, \
              \settingsLocale, and settingsBaseLocale. \
              \Paths are relative to the package directory \
              \being built."
            ]
    | otherwise =
        unlines
            [ "haraglide: cannot read message definitions for locale \""
                <> T.unpack locale
                <> "\""
            , "  looked for: " <> path
            , "  reason: " <> ioeGetErrorString err
            , "  Check that the path is a readable file, \
              \or fix settingsDirectory, settingsLocale, \
              \and settingsBaseLocale."
            ]
