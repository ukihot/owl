{- |
Module      : Haraglide.Plural
Description : CLDR plural categories for integer cardinals.

The built-in table covers Japanese and English. Locales without a
built-in table are rejected at generation time unless the caller
supplies a rule (see "Haraglide.TH" settings).
-}
module Haraglide.Plural
    ( PluralCategory (..)
    , categoryName
    , parseCategory
    , pluralCategoriesFor
    , pluralCategory
    )
where

import Data.Text (Text)

import Haraglide.Locale (Locale, localeLanguage)


-- | CLDR plural categories.
data PluralCategory
    = Zero
    | One
    | Two
    | Few
    | Many
    | Other
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | The CLDR name of a category, e.g. @"one"@.
categoryName :: PluralCategory -> Text
categoryName = \case
    Zero -> "zero"
    One -> "one"
    Two -> "two"
    Few -> "few"
    Many -> "many"
    Other -> "other"


-- | Parse a CLDR category name.
parseCategory :: Text -> Maybe PluralCategory
parseCategory = \case
    "zero" -> Just Zero
    "one" -> Just One
    "two" -> Just Two
    "few" -> Just Few
    "many" -> Just Many
    "other" -> Just Other
    _ -> Nothing


{- | The categories a locale requires, if it has a built-in table.
'Other' is always present and always last.
-}
pluralCategoriesFor :: Locale -> Maybe [PluralCategory]
pluralCategoriesFor locale = case localeLanguage locale of
    "en" -> Just [One, Other]
    "ja" -> Just [Other]
    _ -> Nothing


{- | Classify an integer cardinal for a locale.
Returns 'Nothing' when the locale has no built-in table.
Constant time.
-}
pluralCategory :: Locale -> Integer -> Maybe PluralCategory
pluralCategory locale n = case localeLanguage locale of
    "en" -> Just (if abs n == 1 then One else Other)
    "ja" -> Just Other
    _ -> Nothing
