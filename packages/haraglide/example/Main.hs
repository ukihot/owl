module Main (main) where

import Data.Maybe (fromJust)
import System.IO (hSetEncoding, stdout, utf8)

import Data.Text.IO qualified as TIO

import Haraglide.Locale (LocalePreference (..), mkLocale, resolveLocale)

import Messages.Dispatch qualified as Dispatch
import Messages.En qualified as En
import Messages.Ja qualified as Ja


main :: IO ()
main = do
    hSetEncoding stdout utf8
    TIO.putStrLn En.appTitle
    TIO.putStrLn (En.greeting "yu")
    TIO.putStrLn (Ja.greeting "yu")
    TIO.putStrLn (En.inbox 1)
    TIO.putStrLn (En.inbox 5)
    TIO.putStrLn (Ja.inbox 5)
    let
        locale =
            resolveLocale
                [fromJust (mkLocale "en"), fromJust (mkLocale "ja")]
                LocalePreference {
                    preferredExplicit = Nothing
                    , preferredEnvironment = [fromJust (mkLocale "ja-JP")]
                    , preferredFallback = fromJust (mkLocale "en")
                    }
    TIO.putStrLn (Dispatch.greeting locale "yu")
