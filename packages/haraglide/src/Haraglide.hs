{- |
Module      : Haraglide
Description : Compile-time typed i18n messages from JSON.

See "Haraglide.TH" for generation, "Haraglide.Locale" for locale
resolution, "Haraglide.Segment" for structured rendering, and
"Haraglide.Catalog" for the deliberately separate dynamic path.
-}
module Haraglide
    ( module Haraglide.Catalog
    , module Haraglide.Locale
    , module Haraglide.Plural
    , module Haraglide.Segment
    , module Haraglide.TH
    )
where

import Haraglide.Catalog
import Haraglide.Locale
import Haraglide.Plural
import Haraglide.Segment
import Haraglide.TH

