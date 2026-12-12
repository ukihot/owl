{- |
Module      : Haraglide.Segment
Description : Structured message segments and parameter rendering.

Every generated message has a segment version returning @['Segment']@,
so callers can render links, emphasis, or attributes around
placeholders. Plain-text rendering is 'renderSegments'.
-}
module Haraglide.Segment
    ( Segment (..)
    , renderSegments
    , RenderParam (..)
    )
where

import Data.Text (Text)

import Data.Text qualified as T


-- | A piece of a rendered message.
data Segment
    = -- | Literal text from the message definition.
      TextSegment Text
    | -- | A placeholder: its name and its rendered value.
      PlaceholderSegment Text Text
    deriving stock (Eq, Show)


-- | Render segments as plain text. Single allocation via 'T.concat'.
renderSegments :: [Segment] -> Text
renderSegments segments = T.concat (map segmentText segments)
    where
        segmentText = \case
            TextSegment t -> t
            PlaceholderSegment _ value -> value


{- | How a parameter value is rendered into a message.

Built-in instances cover the basic types. For domain types (dates,
amounts, identifiers), provide an instance; locale-aware formatting is
the instance's business, which keeps haraglide free of formatting
rules.
-}
class RenderParam a where
    renderParam :: a -> Text


instance RenderParam Text where
    renderParam = id
    {-# INLINE renderParam #-}


instance RenderParam String where
    renderParam = T.pack
    {-# INLINE renderParam #-}


instance RenderParam Int where
    renderParam = T.pack . show
    {-# INLINE renderParam #-}


instance RenderParam Integer where
    renderParam = T.pack . show
    {-# INLINE renderParam #-}


instance RenderParam Double where
    renderParam = T.pack . show
    {-# INLINE renderParam #-}


instance RenderParam Bool where
    renderParam b = if b then "true" else "false"
    {-# INLINE renderParam #-}
