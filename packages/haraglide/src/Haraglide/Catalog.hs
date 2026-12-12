{- |
Module      : Haraglide.Catalog
Description : Dynamic message lookup, deliberately separated from typed functions.

Use this only when the message key is not known at compile time.
Keeping it a distinct type makes the untyped path visible in code
review.
-}
module Haraglide.Catalog
    ( Catalog
    , MessageKey
    , mkMessageKey
    , messageKeyText
    , lookupMessage
    , catalogFromFunctions
    , parseIntParam
    , parseIntegerParam
    , parseDoubleParam
    , parseBoolParam
    )
where

import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T


-- | A dotted message key, e.g. @"account.balance"@.
newtype MessageKey = MessageKey Text
    deriving stock (Eq, Ord, Show)


-- | Build a key from dotted text. Empty segments are rejected.
mkMessageKey :: Text -> Maybe MessageKey
mkMessageKey raw
    | T.null raw = Nothing
    | any T.null (T.splitOn "." raw) = Nothing
    | otherwise = Just (MessageKey raw)


-- | The dotted key path as text.
messageKeyText :: MessageKey -> Text
messageKeyText (MessageKey t) = t


-- | A runtime catalog of message renderers keyed by dotted path.
newtype Catalog = Catalog (Map Text (Map Text Text -> Maybe Text))


{- | Build a catalog from renderers. Generated code uses this;
each renderer receives parameters by name.
-}
catalogFromFunctions :: [(Text, Map Text Text -> Maybe Text)] -> Catalog
catalogFromFunctions = Catalog . Map.fromList


{- | Look a message up by key with named parameters.
Returns 'Nothing' for unknown keys, missing parameters, or parameter
values that do not parse as the declared type.
-}
lookupMessage :: Catalog -> MessageKey -> [(Text, Text)] -> Maybe Text
lookupMessage (Catalog table) (MessageKey key) params =
    Map.lookup key table >>= \render -> render (Map.fromList params)


-- | Parse a dynamic parameter value. Used by generated catalogs.
parseIntParam :: Text -> Maybe Int
parseIntParam = parseRead


-- | Parse an integer parameter for dynamic lookup.
parseIntegerParam :: Text -> Maybe Integer
parseIntegerParam = parseRead


-- | Parse a double parameter for dynamic lookup.
parseDoubleParam :: Text -> Maybe Double
parseDoubleParam = parseRead


-- | Parse a boolean parameter for dynamic lookup.
parseBoolParam :: Text -> Maybe Bool
parseBoolParam = \case
    "true" -> Just True
    "false" -> Just False
    _ -> Nothing


parseRead :: Read a => Text -> Maybe a
parseRead raw = case reads (T.unpack raw) of
    [(value, "")] -> Just value
    _ -> Nothing
