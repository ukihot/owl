{- | 費用配賦の説明（設計書 6.24.6、FR-MGT-006）。

配賦額だけでなく、規則の版・基準の値と出典・丸める前の値・
端数の配分先を示し、合計が配賦元に一致すること（MG14）を
読み取りモデルでも確かめられる形にする。
-}
module Query.AllocationView
    ( AllocationView (..)
    , allocationView
    )
where

import Data.Time.Calendar (Day)

import Domain.Management
    ( AllocationLineResult (..)
    , AllocationResult (..)
    , BasisValue (..)
    )
import Domain.Management.Tags (AllocationId, LineTags, PeriodKey)


data AllocationView = AllocationView {
    avwRule :: AllocationId
    , avwVersionFrom :: Day
    , avwPeriod :: PeriodKey
    , avwSourceAmount :: Integer
    , avwTotalAllocated :: Integer
    , avwBalanced :: Bool
    -- ^ 合計が配賦元に一致するか（MG14）。
    , avwRows :: [(LineTags, Rational, Rational, Bool, Integer, Maybe BasisValue)]
    -- ^ 配賦先・基準値・丸める前・端数配分・配賦額・基準の出典情報。
    }
    deriving stock (Eq, Show)


allocationView :: AllocationResult -> [BasisValue] -> AllocationView
allocationView result basisValues =
    AllocationView {
        avwRule = arRule result
        , avwVersionFrom = arVersionFrom result
        , avwPeriod = arPeriod result
        , avwSourceAmount = arSourceAmount result
        , avwTotalAllocated = total
        , avwBalanced = total == arSourceAmount result
        , avwRows =
            [ ( alTarget line
              , alBasisValue line
              , alExact line
              , alRemainderBonus line
              , alAmount line
              , lookupBasis (alTarget line)
              )
            | line <- arLines result
            ]
        }
    where
        total = sum (map alAmount (arLines result))
        lookupBasis target =
            case filter ((== target) . bvTarget) basisValues of
                b : _ -> Just b
                [] -> Nothing
