{-# LANGUAGE TemplateHaskell #-}

{- | 文言：管理会計画面（設計書 6.24.5〜6.24.7）。
文言の正本は @messages/management/budget/@ の JSON 定義。
-}
module Interface.Catalog.Management.Budget
    ( ManagementText (..)
    , managementText
    , periodSeparator
    , percentMark
    , rangeMark
    )
where

import Data.Text (Text)
import Haraglide.TH
    ( defaultSettings
    , haraglideDispatcher
    , settingsBaseLocale
    , settingsDirectory
    )

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/budget"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data ManagementText
    = ManagementTitle
    | BudgetTab
    | AllocationTab
    | ForecastTab
    | PeriodColumn
    | BudgetColumn
    | ActualColumn
    | VarianceColumn
    | RatioColumn
    | TargetColumn
    | BasisColumn
    | ExactColumn
    | AllocatedColumn
    | MedianColumn
    | IntervalColumn
    | EmptyManagement
    | AchievementLabel
    | ShareLabel
    | TrendLabel
    deriving stock (Eq, Show)


managementText :: Language -> ManagementText -> Text
managementText lang = \case
    ManagementTitle -> title (localeOf lang)
    BudgetTab -> tabBudget (localeOf lang)
    AllocationTab -> tabAllocation (localeOf lang)
    ForecastTab -> tabForecast (localeOf lang)
    PeriodColumn -> columnPeriod (localeOf lang)
    BudgetColumn -> columnBudget (localeOf lang)
    ActualColumn -> columnActual (localeOf lang)
    VarianceColumn -> columnVariance (localeOf lang)
    RatioColumn -> columnRatio (localeOf lang)
    TargetColumn -> columnTarget (localeOf lang)
    BasisColumn -> columnBasis (localeOf lang)
    ExactColumn -> columnExact (localeOf lang)
    AllocatedColumn -> columnAllocated (localeOf lang)
    MedianColumn -> columnMedian (localeOf lang)
    IntervalColumn -> columnInterval (localeOf lang)
    EmptyManagement -> empty (localeOf lang)
    AchievementLabel -> achievement (localeOf lang)
    ShareLabel -> share (localeOf lang)
    TrendLabel -> trend (localeOf lang)


periodSeparator, percentMark, rangeMark :: Text
periodSeparator = "-"
percentMark = "%"
rangeMark = "〜"
