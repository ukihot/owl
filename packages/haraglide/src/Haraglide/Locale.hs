{- |
Module      : Haraglide.Locale
Description : Locale tags, normalization, and pure locale resolution.

A @Locale@ is an explicit value. Haraglide never resolves a locale
implicitly: the caller decides once, at the outer shell of the program,
using 'resolveLocale', and passes the result around.
-}
module Haraglide.Locale
    ( Locale
    , mkLocale
    , localeTag
    , localeLanguage
    , LocalePreference (..)
    , resolveLocale
    , parseAcceptLanguage
    )
where

import Data.Char (isAlpha, isDigit, toLower, toUpper)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)

import Data.Text qualified as T


-- | A normalized BCP 47 language tag, e.g. @en@, @ja-JP@, @zh-Hant-TW@.
newtype Locale = Locale Text
    deriving stock (Eq, Ord, Show)


{- | Build a @Locale@ from a tag, normalizing case
(language lowercase, script titlecase, region uppercase).
Returns 'Nothing' for malformed tags.
-}
mkLocale :: Text -> Maybe Locale
mkLocale raw = case T.splitOn "-" raw of
    (lang : rest)
        | isLanguage lang && all isSubtag rest ->
            Just (Locale (T.intercalate "-" (T.toLower lang : map normalizeSubtag rest)))
    _ -> Nothing
    where
        isLanguage t =
            let
                n = T.length t
            in
                n >= 2 && n <= 8 && T.all isAlpha t
        isSubtag t =
            let
                n = T.length t
            in
                n >= 1 && n <= 8 && T.all (\c -> isAlpha c || isDigit c) t
        normalizeSubtag t
            | T.length t == 4 && T.all isAlpha t = titlecase t
            | T.length t == 2 && T.all isAlpha t = T.toUpper t
            | T.length t == 3 && T.all isDigit t = t
            | otherwise = T.toLower t
        titlecase t = case T.uncons t of
            Just (c, rest) -> T.cons (toUpper c) (T.map toLower rest)
            Nothing -> t


-- | The normalized tag, e.g. @"ja-JP"@.
localeTag :: Locale -> Text
localeTag (Locale t) = t


-- | The language subtag, e.g. @"ja"@ for @ja-JP@.
localeLanguage :: Locale -> Text
localeLanguage (Locale t) = T.takeWhile (/= '-') t


-- | Where locale candidates come from, in priority order.
data LocalePreference = LocalePreference {
    preferredExplicit :: Maybe Locale
    , -- An explicit user setting, if any.
      preferredEnvironment :: [Locale]
    -- ^ Environment-derived candidates, most preferred first.
    , preferredFallback :: Locale
    -- ^ The final default.
    }
    deriving stock (Eq, Show)


{- | Choose a locale from the available ones.

Candidates are tried in order: the explicit setting, then environment
candidates. An exact tag match wins over a language-only match
(@ja-JP@ candidate against available @ja@). If nothing matches, the
fallback is returned. This is a total function and is meant to be
called once, at the outer shell.
-}
resolveLocale :: [Locale] -> LocalePreference -> Locale
resolveLocale available pref =
    case firstMatch candidates of
        Just locale -> locale
        Nothing -> preferredFallback pref
    where
        candidates = maybe id (:) (preferredExplicit pref) (preferredEnvironment pref)
        firstMatch [] = Nothing
        firstMatch (c : cs) = case matchOne c of
            Just locale -> Just locale
            Nothing -> firstMatch cs
        matchOne candidate
            | candidate `elem` available = Just candidate
            | otherwise =
                case filter ((== localeLanguage candidate) . localeLanguage) available of
                    (locale : _) -> Just locale
                    [] -> Nothing


{- | Parse an @Accept-Language@ header value into candidates ordered by
quality value. Entries with @q=0@ and malformed entries are dropped.
-}
parseAcceptLanguage :: Text -> [Locale]
parseAcceptLanguage header =
    map snd
        . sortOn (Down . fst)
        $ [ (quality, locale)
          | entry <- T.splitOn "," header
          , let
                (tag, params) = T.breakOn ";" (T.strip entry)
          , Just locale <- [mkLocale (T.strip tag)]
          , let
                quality = parseQuality params
          , quality > 0
          ]
    where
        parseQuality params = case T.stripPrefix ";q=" (T.strip params) of
            Nothing -> 1.0
            Just q
                | T.length q > 32 -> 0
                | otherwise -> case reads (T.unpack (T.strip q)) of
                    [(value, "")]
                        | value > 0 && value <= 1 -> value :: Double
                    _ -> 0
