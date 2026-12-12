{- |
Benchmarks without a benchmarking framework dependency, so the
package stays light. Each measurement reports wall time for a fixed
amount of work; run with @cabal bench@.

The catalog benchmark generates a large synthetic catalog (default
50,000 messages across 50 namespaces, English and Japanese) and
times parsing plus cross-locale validation: the work a splice does
at compile time before emitting declarations.
-}
module Main (main) where

import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import Text.Printf (printf)

import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Haraglide.Internal.Json (JVal (..), parseJson)
import Haraglide.Internal.Model
    ( catalogMessages
    , parseCatalogWith
    , validateCatalog
    )
import Haraglide.Locale
    ( LocalePreference (..)
    , mkLocale
    , resolveLocale
    )
import Haraglide.Segment (RenderParam (..))


main :: IO ()
main = do
    args <- getArgs
    let
        messageCount = case args of
            (n : _) -> read n
            [] -> 50000
    case args of
        (_ : "render" : _) -> benchRender
        (_ : "resolve" : _) -> benchResolve
        _ -> benchCatalog messageCount >> benchRender >> benchResolve


timeIt :: String -> IO a -> IO a
timeIt label action = do
    start <- getMonotonicTimeNSec
    result <- action
    end <- getMonotonicTimeNSec
    printf "%-40s %8.1f ms\n" label (fromIntegral (end - start) / 1.0e6 :: Double)
    pure result


benchCatalog :: Int -> IO ()
benchCatalog count = do
    let
        en = catalogJson count "Message {name} number "
        ja = catalogJson count "{name} message number "
    _ <- evaluate (BL.length en + BL.length ja)
    printf "catalog: %d messages x 2 locales, %d bytes JSON\n" count (BL.length en)
    _ <-
        timeIt "parse JSON only" $
            evaluate
                ( case parseJson (BL.toStrict en) of
                    Right (JObj root) -> length root
                    _ -> -1
                )
    base <-
        timeIt "parse base catalog" $
            evaluate (forceParse (parseCatalogWith [] True "en" (BL.toStrict en)))
    target <-
        timeIt "parse target catalog" $
            evaluate (forceParse (parseCatalogWith [] False "ja" (BL.toStrict ja)))
    errs <-
        timeIt "validate target against base" $
            evaluate (length (validateCatalog base target))
    printf "validation errors: %d\n" errs
    where
        forceParse = \case
            Right def -> Map.size (catalogMessages def) `seq` def
            Left errs -> error (show (length errs))


{- | A synthetic catalog: 50 namespaces, each message taking a name
and an index baked into the literal text.
-}
catalogJson :: Int -> String -> BL.ByteString
catalogJson count literal =
    BB.toLazyByteString $
        BB.char7 '{'
            <> mconcat
                [ namespace ns
                | ns <- [0 .. namespaces - 1]
                ]
            <> BB.char7 '}'
    where
        namespaces = 50 :: Int
        perNamespace = count `div` namespaces
        namespace ns =
            (if ns > 0 then BB.char7 ',' else mempty)
                <> BB.string7 ("\"ns" <> show ns <> "\":{")
                <> mconcat [message ns i | i <- [0 .. perNamespace - 1]]
                <> BB.char7 '}'
        message ns i =
            (if i > 0 then BB.char7 ',' else mempty)
                <> BB.string7
                    ( "\"msg"
                        <> show i
                        <> "\":{\"$params\":{\"name\":\"Text\",\"count\":\"Int\"},\"text\":\""
                        <> literal
                        <> show (ns * perNamespace + i)
                        <> " for {count} items\"}"
                    )


benchRender :: IO ()
benchRender = do
    let
        iterations = 1000000 :: Int
        render :: T.Text -> Int -> T.Text
        render name count =
            "Hello, " <> renderParam name <> "! You have " <> renderParam count <> " messages."
    total <-
        timeIt "render message x1,000,000"
            $ evaluate
            $ sum
                [ T.length (render "yu" i)
                | i <- [1 .. iterations]
                ]
    printf "rendered chars: %d\n" total
    intTotal <-
        timeIt "renderParam Int x1,000,000"
            $ evaluate
            $ sum [T.length (renderParam i) | i <- [1 .. iterations]]
    printf "int chars: %d\n" intTotal


benchResolve :: IO ()
benchResolve = do
    let
        available = [locale | Just locale <- map mkLocale ["en", "ja", "fr", "de"]]
        preference =
            LocalePreference {
                preferredExplicit = Nothing
                , preferredEnvironment =
                    [locale | Just locale <- map mkLocale ["ja-JP", "en"]]
                , preferredFallback = case available of
                    (first : _) -> first
                    [] -> error "unreachable"
                }
        iterations = 1000000 :: Int
    total <-
        timeIt "resolveLocale x1,000,000"
            $ evaluate
            $ sum
                [ T.length (T.pack (show (resolveLocale available preference)))
                | _ <- [1 .. iterations]
                ]
    printf "resolved chars: %d\n" total
