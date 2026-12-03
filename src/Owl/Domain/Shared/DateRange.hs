module Owl.Domain.Shared.DateRange
    ( DateRange
    , mkDateRange
    , rangeStart
    , rangeEnd
    , containsDay
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)


data DateRange = DateRange Day Day
    deriving stock (Data, Eq, Generic, Ord, Show)


mkDateRange :: Day -> Day -> Maybe DateRange
mkDateRange start end
    | start <= end = Just (DateRange start end)
    | otherwise = Nothing


rangeStart :: DateRange -> Day
rangeStart (DateRange start _) = start


rangeEnd :: DateRange -> Day
rangeEnd (DateRange _ end) = end


containsDay :: DateRange -> Day -> Bool
containsDay (DateRange start end) date = start <= date && date <= end
