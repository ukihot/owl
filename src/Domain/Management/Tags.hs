{- | 明細の分類の値（設計書 6.24.1）。

拠点・部門は型を分けて持ち、利用者の分析軸は 'Map' で持つ。
このモジュールは仕訳・勘定科目から参照されるため、管理会計の集約
（"Domain.Management"）には依存しない。
-}
module Domain.Management.Tags
    ( DimensionId
    , DimensionValueId
    , DepartmentId
    , RecurringId
    , SandboxId
    , BudgetId
    , AllocationId
    , PeriodKey
    , mkPeriodKey
    , periodKeyYear
    , periodKeyMonth
    , periodKeyOfDay
    , Axis (..)
    , AxisRequirement (..)
    , LineTags (..)
    , emptyLineTags
    , hasAxisValue
    , Occurrence (..)
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day, toGregorian)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Shared.Id


type DimensionId = Id 'KDimension


type DimensionValueId = Id 'KDimensionValue


type DepartmentId = Id 'KDepartment


type RecurringId = Id 'KRecurring


type SandboxId = Id 'KSandbox


type BudgetId = Id 'KBudget


type AllocationId = Id 'KAllocation


{- | 予算・配賦の期間（年月）。月は 1..12 で、構成子は公開しない。
設計書 6.24.5・6.24.6 の PeriodKey。
-}
data PeriodKey = PeriodKey Integer Int
    deriving stock (Data, Eq, Generic, Ord, Show)


mkPeriodKey :: Integer -> Int -> Maybe PeriodKey
mkPeriodKey year month
    | 1 <= month && month <= 12 = Just (PeriodKey year month)
    | otherwise = Nothing


periodKeyYear :: PeriodKey -> Integer
periodKeyYear (PeriodKey year _) = year


periodKeyMonth :: PeriodKey -> Int
periodKeyMonth (PeriodKey _ month) = month


periodKeyOfDay :: Day -> PeriodKey
periodKeyOfDay day =
    let
        (year, month, _) = toGregorian day
    in
        PeriodKey year month


-- | 分析軸。拠点・部門は標準の軸で、利用者の軸と独立に割り当てられる。
data Axis = OfficeAxis | DepartmentAxis | CustomAxis DimensionId
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 勘定科目ごとの割当の要否（MG2）。既定は 'AxisOptional'。
data AxisRequirement = AxisRequired | AxisOptional | AxisNotUsed
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 仕訳明細の分類（MG1）。金額・勘定科目とは独立で、財務報告・税務に入らない（MG5）。
data LineTags = LineTags {
    tagOffice :: Maybe (Id 'KOffice)
    , tagDepartment :: Maybe DepartmentId
    , tagCustom :: Map DimensionId DimensionValueId
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


emptyLineTags :: LineTags
emptyLineTags = LineTags Nothing Nothing Map.empty


-- | その軸に値が割り当てられているか。
hasAxisValue :: Axis -> LineTags -> Bool
hasAxisValue axis tags = case axis of
    OfficeAxis -> tagOffice tags /= Nothing
    DepartmentAxis -> tagDepartment tags /= Nothing
    CustomAxis dimension -> Map.member dimension (tagCustom tags)


-- | 定期取引の発生回の識別子（6.24.3）。定期取引と発生日で一意。
data Occurrence = Occurrence {
    occurrenceRecurring :: RecurringId
    , occurrenceDay :: Day
    }
    deriving stock (Data, Eq, Generic, Ord, Show)
