{- | プレゼンター：管理会計画面（設計書 6.24.5〜6.24.7）。

予算予実・配賦・予測の読み取りモデルを、表の行と
メーター・スパークライン・予測区間の帯の材料にする。
比率は有理数のまま保持し、表示の丸めはここで一度だけ行う。
-}
module Interface.Presenter.Management.Budget
    ( ManagementTab (..)
    , ManagementScreen (..)
    , presentBudget
    , presentAllocation
    , presentForecast
    )
where

import Data.Ratio (denominator, numerator)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Management (BudgetCellKey (..))
import Domain.Management.Tags (periodKeyMonth, periodKeyYear)
import Domain.Shared.Money (Money (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget
    ( ManagementText (..)
    , managementText
    , percentMark
    , periodSeparator
    , rangeMark
    )
import Query.AllocationView (AllocationView (..))
import Query.BudgetVarianceView
    ( BudgetVarianceRow (..)
    , BudgetVarianceView (..)
    )


data ManagementTab = BudgetTab' | AllocationTab' | ForecastTab'
    deriving stock (Bounded, Enum, Eq, Show)


data ManagementScreen = ManagementScreen {
    msTitle :: Text
    , msTabs :: [(Text, Bool)]
    , msHeader :: [Text]
    , msRows :: [[Text]]
    , msEmpty :: Maybe Text
    , msMeters :: [(Text, Rational)]
    -- ^ 達成率・構成比などのメーター（ラベルと比率）。
    , msSparkline :: [Double]
    , msBands :: [(Double, Double, Double)]
    -- ^ 予測区間（下限・中央値・上限）。
    }
    deriving stock (Eq, Show)


tabs :: Language -> ManagementTab -> [(Text, Bool)]
tabs lang current =
    [ (managementText lang BudgetTab, current == BudgetTab')
    , (managementText lang AllocationTab, current == AllocationTab')
    , (managementText lang ForecastTab, current == ForecastTab')
    ]


presentBudget :: Language -> BudgetVarianceView -> ManagementScreen
presentBudget lang view =
    ManagementScreen {
        msTitle = managementText lang ManagementTitle
        , msTabs = tabs lang BudgetTab'
        , msHeader =
            map
                (managementText lang)
                [PeriodColumn, BudgetColumn, ActualColumn, VarianceColumn, RatioColumn]
        , msRows = map row (bvvRows view)
        , msEmpty =
            if null (bvvRows view)
                then Just (managementText lang EmptyManagement)
                else Nothing
        , msMeters =
            [ (managementText lang AchievementLabel, achievement)
            | Just achievement <- [overallAchievement view]
            ]
        , msSparkline =
            [fromInteger (minor (bvrActual r)) | r <- bvvRows view]
        , msBands = []
        }
    where
        row r =
            [ periodText (bcPeriod (bvrCell r))
            , moneyText (bvrBudget r)
            , moneyText (bvrActual r)
            , moneyText (bvrVariance r)
            , maybe mempty ratioText (bvrRatio r)
            ]
        overallAchievement v =
            let
                budgetTotal = sum [minor (bvrBudget r) | r <- bvvRows v]
                actualTotal = sum [minor (bvrActual r) | r <- bvvRows v]
            in
                if budgetTotal == 0
                    then Nothing
                    else
                        Just
                            ( fromInteger actualTotal
                                / fromInteger budgetTotal
                            )


presentAllocation :: Language -> AllocationView -> ManagementScreen
presentAllocation lang view =
    ManagementScreen {
        msTitle = managementText lang ManagementTitle
        , msTabs = tabs lang AllocationTab'
        , msHeader =
            map
                (managementText lang)
                [TargetColumn, BasisColumn, ExactColumn, AllocatedColumn]
        , msRows =
            [ [ T.show target
              , rationalText basisValue
              , rationalText exact
              , T.show amount
              ]
            | (target, basisValue, exact, _, amount, _) <- avwRows view
            ]
        , msEmpty =
            if null (avwRows view)
                then Just (managementText lang EmptyManagement)
                else Nothing
        , msMeters =
            [ (managementText lang ShareLabel, shareOf amount)
            | (_, _, _, _, amount, _) <- avwRows view
            ]
        , msSparkline = []
        , msBands = []
        }
    where
        shareOf amount
            | avwSourceAmount view == 0 = 0
            | otherwise =
                fromInteger amount / fromInteger (avwSourceAmount view)


presentForecast
    :: Language -> [(Double, Double, Double)] -> ManagementScreen
presentForecast lang bands =
    ManagementScreen {
        msTitle = managementText lang ManagementTitle
        , msTabs = tabs lang ForecastTab'
        , msHeader =
            map
                (managementText lang)
                [PeriodColumn, MedianColumn, IntervalColumn]
        , msRows =
            [ [T.show index, doubleText median, doubleText lower <> bandSeparator <> doubleText upper]
            | (index, (lower, median, upper)) <- zip [1 :: Int ..] bands
            ]
        , msEmpty =
            if null bands
                then Just (managementText lang EmptyManagement)
                else Nothing
        , msMeters = []
        , msSparkline = [median | (_, median, _) <- bands]
        , msBands = bands
        }
    where
        bandSeparator = rangeMark


periodText period =
    T.show (periodKeyYear period) <> periodSeparator <> T.show (periodKeyMonth period)


moneyText :: Money -> Text
moneyText = T.show . minor


ratioText :: Rational -> Text
ratioText ratio =
    T.show (round (ratio * 100) :: Integer) <> percentMark


rationalText :: Rational -> Text
rationalText ratio
    | denominator ratio == 1 = T.show (numerator ratio)
    | otherwise =
        T.show (fromRational ratio :: Double)


doubleText :: Double -> Text
doubleText = T.show . (round :: Double -> Integer)
