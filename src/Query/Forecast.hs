{- | 確率的資金繰り予測（設計書 6.24.7、FR-MGT-007・009・012〜014）。

予測は Query の純粋な計算で、帳簿に記録しない。乱数は 'ForecastSpec' の
シードから作る SplitMix64 で生成し、時計・実行環境に依存しない（再現性）。
点推定だけを出さず、中央値と予測区間・資金不足の確率とそのモンテカルロ
誤差を併せて示す。学習データが不足するときは確率的な予測を出さず、
期日ベースの推計だけを返す。

決済時期は離散時間生存モデル（補対数対数リンク、person-period 形式の
二項 GLM を IRLS で推定）で扱い、打切り（未決済）を含める。
比較の基準として Kaplan–Meier 推定と期日ベースの推計を併せて示す。
新しいモデルは、バックテストで基準より改善した場合にだけ採用可能とする。
-}
module Query.Forecast
    ( -- * 入力
      SettlementObservation (..)
    , ForecastItem (..)
    , ScheduledFlow (..)
    , ForecastStep (..)
    , ForecastSpec (..)

      -- * 生存モデル
    , kaplanMeier
    , DiscreteSurvivalModel
    , fittedCoefficients
    , fittedObservations
    , fittedEvents
    , fittedLogLikelihood
    , ForecastError (..)
    , fitDiscreteSurvival
    , hazardAt
    , survivalAt
    , settleWithin
    , expectedDuration

      -- * 予測
    , Quantiles (..)
    , LiquidityRisk (..)
    , Contribution (..)
    , FittedModelInfo (..)
    , ForecastWarning (..)
    , CashFlowForecastView (..)
    , cashFlowForecast
    , baselineForecast

      -- * 評価指標とバックテスト
    , mae
    , rmse
    , mase
    , brier
    , crpsSamples
    , pinball
    , coverage
    , calibration
    , BacktestCase (..)
    , BacktestCaseResult (..)
    , ForecastValidationView (..)
    , forecastValidation

      -- * 乱数（決定論的）
    , splitMixNext
    , uniform01
    )
where

import Data.Bits (shiftR, xor)
import Data.List (nub, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..), minor)


-- 入力 ----------------------------------------------------------------------

-- | 決済までの期間の観測。決済済みは決済までの期間、未決済は打切りまでの期間。
data SettlementObservation = SettlementObservation {
    soId :: Text
    , soCounterparty :: Maybe Text
    , soAmount :: Integer
    , soDuration :: Int
    , soSettled :: Bool
    , soCovariates :: [Double]
    }
    deriving stock (Eq, Show)


-- | 未決済の債権債務（金額は入金を正、出金を負）。
data ForecastItem = ForecastItem {
    fiId :: Text
    , fiAmount :: Integer
    , fiAge :: Int
    -- ^ 既に未決済の期間（日）
    , fiDueIn :: Int
    -- ^ 期日までの期間（ステップ数。負は期日超過）
    , fiCovariates :: [Double]
    , fiCounterparty :: Maybe Text
    }
    deriving stock (Eq, Show)


-- | 定期取引・予定の入出金（ステップ番号は 1 から）。
data ScheduledFlow = ScheduledFlow {
    sfStep :: Int
    , sfAmount :: Integer
    , sfLabel :: Text
    }
    deriving stock (Eq, Show)


data ForecastStep = DayStep | WeekStep
    deriving stock (Eq, Show)


data ForecastSpec = ForecastSpec {
    fsBaseTx :: Maybe (Id 'KTx)
    , fsOrigin :: Day
    , fsHorizon :: Int
    , fsStep :: ForecastStep
    , fsFloor :: Money
    , fsRuns :: Int
    , fsSeed :: Word64
    , fsModel :: Text
    , fsLevels :: [Rational]
    }
    deriving stock (Eq, Show)


stepDays :: ForecastStep -> Int
stepDays = \case
    DayStep -> 1
    WeekStep -> 7


-- Kaplan–Meier --------------------------------------------------------------

{- | Kaplan–Meier 推定 @Ŝ(t) = Π (1 - d_i / n_i)@。

打切りは、その時点の直前まで観測されていた件数に含める。
決済のあった時点ごとに @(t, S(t))@ を返す。
-}
kaplanMeier :: [SettlementObservation] -> [(Int, Double)]
kaplanMeier observations =
    go 1 (sortOn (\(t, _, _) -> t) eventTimes)
    where
        eventTimes =
            [ (t, length settledAt, atRisk t)
            | t <- distinct [soDuration o | o <- observations, soSettled o]
            , let
                settledAt = [o | o <- observations, soSettled o, soDuration o == t]
            ]
        atRisk t = length [o | o <- observations, soDuration o >= t]
        distinct = nub . sort
        go _ [] = []
        go survival ((t, d, n) : rest) =
            let
                survival' = survival * (1 - fromIntegral d / fromIntegral n)
            in
                (t, survival') : go survival' rest


-- 離散時間生存モデル --------------------------------------------------------

data ForecastError
    = NoSettledObservations
    | SingularDesign
    | InvalidSpec Text
    deriving stock (Eq, Show)


{- | 補対数対数リンクの離散時間生存モデル。

@λ(t|x) = 1 - exp(-exp(η))@、@η = γ0 + Σ γm Bm(t) + βᵀx@。
基準ハザードの基底は @log t@ の自然スプライン（3 自由度）で近似する。
推定は person-period 形式の二項 GLM の IRLS（リッジ正則化付き）。
-}
data DiscreteSurvivalModel = DiscreteSurvivalModel {
    fittedCoefficients :: [Double]
    , fittedObservations :: Int
    , fittedEvents :: Int
    , fittedLogLikelihood :: Double
    , covariateCount :: Int
    }
    deriving stock (Eq, Show)


-- | 基準ハザードの基底（log t の自然スプライン、結節点は固定）。
baselineBasis :: Int -> [Double]
baselineBasis t =
    let
        u = log (fromIntegral (max 1 t))
        hinge knot = max 0 (u - knot) ^ (3 :: Int)
        -- 自然スプラインの基底（結節点 1・2・3・4）。d_k の分母は最右の結節点との差
        d knot = (hinge knot - hinge 4) / (4 - knot)
    in
        [u, d 1 - d 3, d 2 - d 3]


designRow :: Int -> [Double] -> [Double]
designRow t covariates = 1 : baselineBasis t <> covariates


-- | person-period 形式へ展開して IRLS で推定する。打切りは決済なしの行として含める。
fitDiscreteSurvival
    :: [SettlementObservation] -> Either ForecastError DiscreteSurvivalModel
fitDiscreteSurvival observations
    | settledCount == 0 = Left NoSettledObservations
    | otherwise = case irls rows dimension of
        Nothing -> Left SingularDesign
        Just coefficients ->
            Right
                DiscreteSurvivalModel {
                    fittedCoefficients = coefficients
                    , fittedObservations = length observations
                    , fittedEvents = settledCount
                    , fittedLogLikelihood = logLikelihood coefficients rows
                    , covariateCount = covariates
                    }
    where
        settledCount = length (filter soSettled observations)
        covariates = maximum (0 : map (length . soCovariates) observations)
        dimension = 4 + covariates
        -- person-period 行は (期間・共変量・結果) で集約し、重み付きで推定する
        rows =
            [ (designRow t covariates, y, fromIntegral count)
            | ((t, covariates, y), count) <-
                Map.toList $
                    Map.fromListWith
                        (+)
                        [ ((t, pad (soCovariates o), y), 1 :: Int)
                        | o <- observations
                        , t <- [1 .. max 1 (soDuration o)]
                        , let
                            y = if soSettled o && t == soDuration o then 1 else 0
                        ]
            ]
        pad xs = take covariates (xs <> repeat 0)


logLikelihood :: [Double] -> [([Double], Double, Double)] -> Double
logLikelihood coefficients rows =
    sum
        [ count * (y * log (max epsilon mu) + (1 - y) * log (max epsilon (1 - mu)))
        | (row, y, count) <- rows
        , let
            mu = cloglog (dot coefficients row)
        ]
    where
        epsilon = 1e-12


cloglog :: Double -> Double
cloglog eta = 1 - exp (negate (exp (clamp eta)))
    where
        clamp = max (-30) . min 30


dot :: [Double] -> [Double] -> Double
dot xs ys = sum (zipWith (*) xs ys)


-- | IRLS（補対数対数リンク）。発散を避けるためリッジとステップ制限を付ける。
irls :: [([Double], Double, Double)] -> Int -> Maybe [Double]
irls rows dimension = go (replicate dimension 0) (50 :: Int)
    where
        go beta 0 = Just beta
        go beta stepsLeft =
            let
                (xtwx, xtwz) = foldl' accumulate (zeroMatrix, replicate dimension 0) rows
                accumulate (matrix, vector) (row, y, count) =
                    let
                        eta = dot beta row
                        mu = cloglog eta
                        -- dμ/dη = exp(η - exp(η))
                        dmu = exp (clampEta eta - exp (clampEta eta))
                        variance = max 1e-10 (mu * (1 - mu))
                        weight = count * dmu * dmu / variance
                        z = eta + (y - mu) / max 1e-10 dmu
                    in
                        ( addOuter weight row matrix
                        , zipWith (+) vector (map (\x -> weight * x * z) row)
                        )
                clampEta = max (-30) . min 30
                zeroMatrix = replicate dimension (replicate dimension 0)
                addOuter weight row matrix =
                    [ [ cell + weight * xi * xj
                      | (cell, xj) <- zip cells row
                      ]
                    | (cells, xi) <- zip matrix row
                    ]
                ridge = 1e-6
                regularized =
                    [ [ cell + (if i == j then ridge else 0)
                      | (j, cell) <- zip [0 :: Int ..] cells
                      ]
                    | (i, cells) <- zip [0 :: Int ..] xtwx
                    ]
            in
                case solveLinear regularized xtwz of
                    Nothing -> Nothing
                    Just next
                        | maximum (map abs (zipWith (-) next beta)) < 1e-9 -> Just next
                        | any (\x -> isNaN x || isInfinite x) next -> Nothing
                        | otherwise -> go next (stepsLeft - 1)


-- | ガウス消去（部分ピボット）。
solveLinear :: [[Double]] -> [Double] -> Maybe [Double]
solveLinear matrix vector
    | any (\row -> length row /= n) matrix || length vector /= n = Nothing
    | otherwise = backSubstitute <$> eliminate 0 augmented
    where
        n = length vector
        augmented = zipWith (<>) matrix (map pure vector)
        eliminate col rows
            | col >= n = Just rows
            | otherwise =
                let
                    (before, candidates) = splitAt col rows
                    pivot = foldl' pick Nothing (zip [0 ..] candidates)
                    pick best (i, row) = case best of
                        Just (_, bestRow)
                            | abs (bestRow !! col) >= abs (row !! col) -> best
                        _ -> Just (i, row)
                in
                    case pivot of
                        Just (i, pivotRow)
                            | abs (pivotRow !! col) > 1e-12 ->
                                let
                                    others =
                                        [ row
                                        | (j, row) <- zip [0 ..] candidates
                                        , j /= i
                                        ]
                                    eliminated =
                                        [ zipWith
                                            (-)
                                            row
                                            (map (* (row !! col / pivotRow !! col)) pivotRow)
                                        | row <- others
                                        ]
                                in
                                    eliminate (col + 1) (before <> [pivotRow] <> eliminated)
                        _ -> Nothing
        backSubstitute rows = foldl' step [] (reverse (zip [0 ..] rows))
            where
                step acc (i, row) =
                    let
                        known = sum (zipWith (*) (drop (i + 1) (take n row)) acc)
                        value = (last row - known) / (row !! i)
                    in
                        value : acc


hazardAt :: DiscreteSurvivalModel -> Int -> [Double] -> Double
hazardAt model t covariates =
    cloglog (dot (fittedCoefficients model) (designRow t (pad covariates)))
    where
        pad xs = take (covariateCount model) (xs <> repeat 0)


-- | @S(t) = Π_{s=1..t} (1 - λ(s))@。@S(0) = 1@。
survivalAt :: DiscreteSurvivalModel -> Int -> [Double] -> Double
survivalAt model t covariates =
    product [1 - hazardAt model s covariates | s <- [1 .. t]]


-- | 既に @a@ 期間未決済の債権が、今後 @h@ 期間以内に決済される確率。
settleWithin :: DiscreteSurvivalModel -> Int -> Int -> [Double] -> Double
settleWithin model age horizon covariates
    | survivalAge <= 0 = 1
    | otherwise = clamp01 (1 - survivalAt model (age + horizon) covariates / survivalAge)
    where
        survivalAge = survivalAt model age covariates
        clamp01 = max 0 . min 1


-- | 期待決済期間（上限までで打ち切る）。
expectedDuration :: DiscreteSurvivalModel -> Int -> [Double] -> Double
expectedDuration model limit covariates =
    sum
        [ fromIntegral t * hazardAt model t covariates * survivalAt model (t - 1) covariates
        | t <- [1 .. limit]
        ]
        + fromIntegral limit * survivalAt model limit covariates


-- 乱数（SplitMix64） --------------------------------------------------------

splitMixNext :: Word64 -> (Word64, Word64)
splitMixNext seed =
    let
        seed' = seed + 0x9E3779B97F4A7C15
        z1 = (seed' `xor` (seed' `shiftR` 30)) * 0xBF58476D1CE4E5B9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
        z3 = z2 `xor` (z2 `shiftR` 31)
    in
        (z3, seed')


-- | [0,1) の一様乱数と次のシード。
uniform01 :: Word64 -> (Double, Word64)
uniform01 seed =
    let
        (word, seed') = splitMixNext seed
    in
        (fromIntegral (word `shiftR` 11) / 9007199254740992, seed')


-- 予測 ----------------------------------------------------------------------

data Quantiles = Quantiles {
    qMedian :: Integer
    , qIntervals :: [(Rational, Integer, Integer)]
    }
    deriving stock (Eq, Show)


data LiquidityRisk = LiquidityRisk {
    lrShortfallProbability :: Double
    , lrShortfallSE :: Double
    , lrWilson :: (Double, Double)
    , lrFirstPassage :: [(Int, Double)]
    -- ^ ステップごとの初到達の累積確率
    , lrMinBalanceQuantiles :: Quantiles
    , lrCfar :: [(Rational, Integer)]
    , lrExpectedShortfall :: [(Rational, Double)]
    , lrRequiredLiquidity :: [(Rational, Integer)]
    }
    deriving stock (Eq, Show)


data Contribution = Contribution {
    contribLabel :: Text
    , contribExpectedAmount :: Double
    , contribItems :: Int
    }
    deriving stock (Eq, Show)


data FittedModelInfo = FittedModelInfo {
    fittedModelName :: Text
    , fittedParameters :: [Double]
    , fittedTrainingCount :: Int
    , fittedTrainingEvents :: Int
    , fittedKaplanMeier :: [(Int, Double)]
    }
    deriving stock (Eq, Show)


data ForecastWarning
    = InsufficientHistory Int
    | SparseCounterparty Text Int
    | ModelFitFailed Text
    deriving stock (Eq, Show)


data CashFlowForecastView = CashFlowForecastView {
    cfvSpec :: ForecastSpec
    , cfvOpening :: Money
    , cfvReconciled :: Maybe Day
    , cfvProbabilistic :: Bool
    , cfvBands :: [(Day, Quantiles)]
    , cfvBaseline :: [(Day, Integer)]
    , cfvLiquidity :: LiquidityRisk
    , cfvContributions :: [Contribution]
    , cfvFitted :: [FittedModelInfo]
    , cfvWarnings :: [ForecastWarning]
    }
    deriving stock (Eq, Show)


-- | 決済がこの件数未満なら確率的な予測を出さない（6.24.7.2 の既定）。
minimumSettled :: Int
minimumSettled = 20


{- | 期日ベースの確定的な推計（比較の基準）。

期日を過ぎた未決済は最初のステップに入れる。これは基準の推計であり、
確率的な予測の代わりにはしない。
-}
baselineForecast
    :: ForecastSpec -> Money -> [ForecastItem] -> [ScheduledFlow] -> [(Day, Integer)]
baselineForecast spec opening items scheduled =
    [ (addDays (fromIntegral (stepDays (fsStep spec) * step)) (fsOrigin spec), balanceAt step)
    | step <- [1 .. fsHorizon spec]
    ]
    where
        balanceAt step =
            minor opening
                + sum [fiAmount item | item <- items, max 1 (fiDueIn item) <= step]
                + sum [sfAmount flow | flow <- scheduled, sfStep flow <= step]


{- | 確率的資金繰り予測。

未決済の債権債務は決済時期の分布から引き、定期取引・予定を加えて
モンテカルロ法で統合する。同じ 'ForecastSpec' からは同じ結果になる。
-}
cashFlowForecast
    :: ForecastSpec
    -> Money
    -> Maybe Day
    -> [SettlementObservation]
    -> [ForecastItem]
    -> [ScheduledFlow]
    -> CashFlowForecastView
cashFlowForecast spec opening reconciled training items scheduled =
    CashFlowForecastView {
        cfvSpec = spec
        , cfvOpening = opening
        , cfvReconciled = reconciled
        , cfvProbabilistic = probabilistic
        , cfvBands = bands
        , cfvBaseline = baselineForecast spec opening items scheduled
        , cfvLiquidity = liquidity
        , cfvContributions = contributions
        , cfvFitted = fittedInfo
        , cfvWarnings = warnings
        }
    where
        settledCount = length (filter soSettled training)
        fitResult = fitDiscreteSurvival training
        probabilistic = settledCount >= minimumSettled && isRight fitResult
        isRight (Right _) = True
        isRight (Left _) = False
        warnings =
            [InsufficientHistory settledCount | settledCount < minimumSettled]
                <> [ ModelFitFailed (T.pack (show e))
                   | Left e <- [fitResult]
                   , settledCount >= minimumSettled
                   ]
                <> sparseWarnings
        sparseWarnings =
            [ SparseCounterparty name count
            | (name, count) <- Map.toList counterpartySettled
            , count < minimumSettled
            , name `elem` mapMaybe' fiCounterparty items
            ]
        counterpartySettled :: Map Text Int
        counterpartySettled =
            Map.fromListWith
                (+)
                [ (name, 1)
                | o <- training
                , soSettled o
                , Just name <- [soCounterparty o]
                ]
        mapMaybe' f = foldr (\x acc -> maybe acc (: acc) (f x)) []
        fittedInfo = case fitResult of
            Right model ->
                [ FittedModelInfo {
                    fittedModelName = fsModel spec
                    , fittedParameters = fittedCoefficients model
                    , fittedTrainingCount = fittedObservations model
                    , fittedTrainingEvents = fittedEvents model
                    , fittedKaplanMeier = kaplanMeier training
                    }
                ]
            Left _ -> []
        paths = case (probabilistic, fitResult) of
            (True, Right model) -> simulate spec opening model items scheduled
            _ -> []
        bands
            | probabilistic =
                [ ( addDays (fromIntegral (stepDays (fsStep spec) * step)) (fsOrigin spec)
                  , quantilesOf (fsLevels spec) [path !! (step - 1) | path <- paths]
                  )
                | step <- [1 .. fsHorizon spec]
                ]
            | otherwise = []
        liquidity
            | probabilistic = liquidityRisk spec paths
            | otherwise = emptyLiquidity (fsLevels spec)
        contributions =
            [ Contribution "open-items" expectedOpen (length items)
            , Contribution "scheduled" (fromIntegral scheduledTotal) (length scheduled)
            ]
        expectedOpen = case fitResult of
            Right model ->
                sum
                    [ fromIntegral (fiAmount item)
                        * settleWithin
                            model
                            (fiAge item)
                            (fsHorizon spec * stepDays (fsStep spec))
                            (fiCovariates item)
                    | item <- items
                    ]
            Left _ -> 0
        scheduledTotal =
            sum [sfAmount flow | flow <- scheduled, sfStep flow <= fsHorizon spec]


emptyLiquidity :: [Rational] -> LiquidityRisk
emptyLiquidity levels =
    LiquidityRisk {
        lrShortfallProbability = 0
        , lrShortfallSE = 0
        , lrWilson = (0, 0)
        , lrFirstPassage = []
        , lrMinBalanceQuantiles = Quantiles 0 [(level, 0, 0) | level <- levels]
        , lrCfar = [(level, 0) | level <- levels]
        , lrExpectedShortfall = [(level, 0) | level <- levels]
        , lrRequiredLiquidity = [(level, 0) | level <- levels]
        }


{- | 経路の生成。債権債務ごと・経路ごとにシードを分け、識別子の順で固定する。

決済までの日数は条件付き分布 @P(T = t | T > a)@ から逆関数法で引き、
ステップへ切り上げる。期間内に決済しない経路では入出金しない。
-}
simulate
    :: ForecastSpec
    -> Money
    -> DiscreteSurvivalModel
    -> [ForecastItem]
    -> [ScheduledFlow]
    -> [[Integer]]
simulate spec opening model items scheduled =
    [pathFor run | run <- [0 .. runs - 1]]
    where
        runs = max 1 (fsRuns spec)
        horizon = fsHorizon spec
        daysPerStep = stepDays (fsStep spec)
        sortedItems = sortOn fiId items
        itemOf (item, _, _) = item
        scheduledByStep :: Map Int Integer
        scheduledByStep =
            Map.fromListWith
                (+)
                [(sfStep flow, sfAmount flow) | flow <- scheduled, sfStep flow <= horizon]
        pathFor run =
            let
                flows :: Map Int Integer
                flows =
                    Map.fromListWith
                        (+)
                        ( Map.toList scheduledByStep
                            <> [ (step, fiAmount (itemOf curve))
                               | (index, curve) <- zip [0 :: Int ..] curves
                               , Just step <- [settlementStep run index curve]
                               ]
                        )
                stepBalances =
                    scanl1
                        (+)
                        [ Map.findWithDefault 0 step flows
                        | step <- [1 .. horizon]
                        ]
            in
                map (minor opening +) stepBalances
        -- 債権債務ごとに生存曲線を一度だけ作る（経路ごとに再計算しない）
        curves =
            [ ( item
              , survivalAt model (fiAge item) (fiCovariates item)
              , [ survivalAt model (fiAge item + t) (fiCovariates item)
                | t <- [1 .. horizon * daysPerStep]
                ]
              )
            | item <- sortedItems
            ]
        settlementStep run index (_item, survivalAge, curve) =
            let
                seed =
                    fsSeed spec
                        + fromIntegral run * 0x100000001B3
                        + fromIntegral index * 0x9E3779B97F4A7C15
                (u, _) = uniform01 seed
                -- 条件付き分布の逆関数：S(a+t)/S(a) <= 1-u となる最小の t
                target = (1 - u) * survivalAge
                days = [t | (t, survival) <- zip [1 ..] curve, survival <= target]
            in
                case days of
                    t : _ -> Just ((t + daysPerStep - 1) `div` daysPerStep)
                    [] -> Nothing


quantilesOf :: [Rational] -> [Integer] -> Quantiles
quantilesOf levels values =
    Quantiles {
        qMedian = empiricalQuantile 0.5 sorted
        , qIntervals =
            [ ( level
              , empiricalQuantile ((1 - fromRational level) / 2) sorted
              , empiricalQuantile ((1 + fromRational level) / 2) sorted
              )
            | level <- levels
            ]
        }
    where
        sorted = sort values


empiricalQuantile :: Double -> [Integer] -> Integer
empiricalQuantile _ [] = 0
empiricalQuantile p sorted =
    sorted !! index
    where
        index =
            max
                0
                ( min
                    (length sorted - 1)
                    (ceiling (p * fromIntegral (length sorted)) - 1)
                )


liquidityRisk :: ForecastSpec -> [[Integer]] -> LiquidityRisk
liquidityRisk spec paths =
    LiquidityRisk {
        lrShortfallProbability = probability
        , lrShortfallSE = sqrt (probability * (1 - probability) / fromIntegral runs)
        , lrWilson = wilson probability runs
        , lrFirstPassage =
            [ ( step
              , fromIntegral (length [tau | Just tau <- firstPassages, tau <= step])
                    / fromIntegral runs
              )
            | step <- [1 .. fsHorizon spec]
            ]
        , lrMinBalanceQuantiles = quantilesOf levels minimums
        , lrCfar =
            [ (level, lowerQuantile level finalBalances - medianFinal)
            | level <- levels
            ]
        , lrExpectedShortfall =
            [ (level, expectedShortfall level)
            | level <- levels
            ]
        , lrRequiredLiquidity =
            [ ( level
              , max 0 (floorAmount - lowerQuantile level minimums)
              )
            | level <- levels
            ]
        }
    where
        runs = max 1 (length paths)
        floorAmount = minor (fsFloor spec)
        levels = fsLevels spec
        firstPassages =
            [ case [step | (step, balance) <- zip [1 ..] path, balance <= floorAmount] of
                step : _ -> Just step
                [] -> Nothing
            | path <- paths
            ]
        shortfalls = length [() | Just _ <- firstPassages]
        probability = fromIntegral shortfalls / fromIntegral runs
        minimums = map minimum paths
        finalBalances = map last paths
        medianFinal = empiricalQuantile 0.5 (sort finalBalances)
        lowerQuantile level values =
            empiricalQuantile ((1 - fromRational level) / 2) (sort values)
        expectedShortfall level =
            let
                threshold = lowerQuantile level minimums
                tailValues = [m | m <- minimums, m <= threshold]
            in
                if null tailValues
                    then 0
                    else
                        fromIntegral (sum [floorAmount - m | m <- tailValues])
                            / fromIntegral (length tailValues)


-- | Wilson の区間（95%）。
wilson :: Double -> Int -> (Double, Double)
wilson p n =
    (max 0 (center - half), min 1 (center + half))
    where
        z = 1.96
        n' = fromIntegral n
        denominator = 1 + z * z / n'
        center = (p + z * z / (2 * n')) / denominator
        half =
            z
                * sqrt (p * (1 - p) / n' + z * z / (4 * n' * n'))
                / denominator


-- 評価指標 ------------------------------------------------------------------

mae :: [Double] -> [Double] -> Double
mae actual predicted
    | null pairs = 0
    | otherwise = sum [abs (y - yhat) | (y, yhat) <- pairs] / fromIntegral (length pairs)
    where
        pairs = zip actual predicted


rmse :: [Double] -> [Double] -> Double
rmse actual predicted
    | null pairs = 0
    | otherwise =
        sqrt (sum [(y - yhat) ^ (2 :: Int) | (y, yhat) <- pairs] / fromIntegral (length pairs))
    where
        pairs = zip actual predicted


-- | 季節周期 @m@ の素朴な予測に対する改善度。
mase :: Int -> [Double] -> [Double] -> Double
mase season actual predicted
    | scale == 0 = 0
    | otherwise = mae actual predicted / scale
    where
        differences =
            [ abs (y - lagged)
            | (y, lagged) <- zip (drop season actual) actual
            ]
        scale
            | null differences = 0
            | otherwise = sum differences / fromIntegral (length differences)


brier :: [Double] -> [Bool] -> Double
brier probabilities outcomes
    | null pairs = 0
    | otherwise =
        sum [(p - outcome) ^ (2 :: Int) | (p, outcome) <- pairs]
            / fromIntegral (length pairs)
    where
        pairs = zip probabilities (map (\o -> if o then 1 else 0) outcomes)


-- | 標本による CRPS の推定。
crpsSamples :: [Double] -> Double -> Double
crpsSamples samples actual
    | null samples = 0
    | otherwise =
        meanAbsolute
            - pairMean / 2
    where
        n = fromIntegral (length samples)
        meanAbsolute = sum [abs (x - actual) | x <- samples] / n
        pairMean =
            sum [abs (x - y) | x <- samples, y <- samples] / (n * n)


pinball :: Double -> Double -> Double -> Double
pinball tau quantile actual =
    max (tau * (actual - quantile)) ((tau - 1) * (actual - quantile))


coverage :: [(Double, Double)] -> [Double] -> Double
coverage intervals actual
    | null pairs = 0
    | otherwise =
        fromIntegral (length [() | ((lo, hi), y) <- pairs, lo <= y && y <= hi])
            / fromIntegral (length pairs)
    where
        pairs = zip intervals actual


-- | 予測確率の区間ごとの実際の発生率（較正）。
calibration :: [Double] -> [Bool] -> [(Double, Double, Int)]
calibration probabilities outcomes =
    [ (lo, rate, count)
    | bucket <- [0 .. 9 :: Int]
    , let
        lo = fromIntegral bucket / 10
        inBucket =
            [ outcome
            | (p, outcome) <- zip probabilities outcomes
            , lo <= p && p < lo + 0.1 || (bucket == 9 && p == 1)
            ]
        count = length inBucket
        rate =
            if count == 0
                then 0
                else fromIntegral (length (filter id inBucket)) / fromIntegral count
    , count > 0
    ]


-- バックテスト --------------------------------------------------------------

data BacktestCase = BacktestCase {
    bcOrigin :: Day
    , bcSpec :: ForecastSpec
    , bcOpening :: Money
    , bcTraining :: [SettlementObservation]
    -- ^ 起点の時点で記録済みだった情報だけ（記録軸で切るのは呼び出し側の責務）
    , bcItems :: [ForecastItem]
    , bcScheduled :: [ScheduledFlow]
    , bcActual :: [Integer]
    -- ^ ステップごとの実績残高
    }
    deriving stock (Eq, Show)


data BacktestCaseResult = BacktestCaseResult {
    bcrOrigin :: Day
    , bcrMae :: Double
    , bcrBaselineMae :: Double
    , bcrCrps :: Double
    , bcrCoverage :: Double
    , bcrProbabilistic :: Bool
    }
    deriving stock (Eq, Show)


data ForecastValidationView = ForecastValidationView {
    fvvCases :: [BacktestCaseResult]
    , fvvMae :: Double
    , fvvBaselineMae :: Double
    , fvvRmse :: Double
    , fvvMase :: Double
    , fvvBrier :: Double
    , fvvCrps :: Double
    , fvvPinball :: Double
    , fvvCoverage :: Double
    , fvvImprovesOnBaseline :: Bool
    , fvvAdoptable :: Bool
    -- ^ 基準より改善した場合にだけ採用可能（改善しなければ既定にしない）
    }
    deriving stock (Eq, Show)


{- | ローリングオリジンのバックテスト。

各起点の予測は、その起点の時点で記録済みだった情報（'bcTraining'・
'bcItems'）だけから作る。モデルの採用可否は、同じ起点の集合で
期日ベースの基準より MAE が改善した場合にだけ真になる。
-}
forecastValidation :: [BacktestCase] -> ForecastValidationView
forecastValidation cases =
    ForecastValidationView {
        fvvCases = results
        , fvvMae = meanOf bcrMae
        , fvvBaselineMae = meanOf bcrBaselineMae
        , fvvRmse = rmseAll
        , fvvMase = maseAll
        , fvvBrier = brierAll
        , fvvCrps = meanOf bcrCrps
        , fvvPinball = pinballAll
        , fvvCoverage = meanOf bcrCoverage
        , fvvImprovesOnBaseline = improves
        , fvvAdoptable = improves
        }
    where
        evaluated = map evaluate cases
        results = [r | (r, _, _, _) <- evaluated]
        meanOf f
            | null results = 0
            | otherwise = sum (map f results) / fromIntegral (length results)
        improves =
            not (null results)
                && all bcrProbabilistic results
                && meanOf bcrMae < meanOf bcrBaselineMae
        allActual = concatMap (map fromIntegral . bcActual) cases
        allMedian = concatMap snd3 evaluated
        snd3 (_, medians, _, _) = medians
        rmseAll = rmse allActual allMedian
        maseAll = mase 1 allActual allMedian
        brierAll =
            brier
                [probability | (_, _, probability, _) <- evaluated]
                [shortfall | (_, _, _, shortfall) <- evaluated]
        pinballAll =
            case zip allMedian allActual of
                [] -> 0
                pairs ->
                    sum [pinball 0.5 q y | (q, y) <- pairs]
                        / fromIntegral (length pairs)
        evaluate backtestCase =
            let
                spec = bcSpec backtestCase
                view =
                    cashFlowForecast
                        spec
                        (bcOpening backtestCase)
                        Nothing
                        (bcTraining backtestCase)
                        (bcItems backtestCase)
                        (bcScheduled backtestCase)
                actual = map fromIntegral (bcActual backtestCase)
                medians =
                    if cfvProbabilistic view
                        then map (fromIntegral . qMedian . snd) (cfvBands view)
                        else map (fromIntegral . snd) (cfvBaseline view)
                baseline = map (fromIntegral . snd) (cfvBaseline view)
                intervals80 =
                    [ case [interval | interval@(level, _, _) <- qIntervals quantiles, level == 4 / 5] of
                        (_, lo, hi) : _ -> (fromIntegral lo, fromIntegral hi)
                        [] -> (fromIntegral (qMedian quantiles), fromIntegral (qMedian quantiles))
                    | (_, quantiles) <- cfvBands view
                    ]
                finalActual = fromMaybe 0 (lastMaybe actual)
                crps = case fitDiscreteSurvival (bcTraining backtestCase) of
                    Right model
                        | cfvProbabilistic view ->
                            crpsSamples
                                ( map
                                    (fromIntegral . last)
                                    ( simulate
                                        spec
                                        (bcOpening backtestCase)
                                        model
                                        (bcItems backtestCase)
                                        (bcScheduled backtestCase)
                                    )
                                )
                                finalActual
                    _ -> 0
                result =
                    BacktestCaseResult {
                        bcrOrigin = bcOrigin backtestCase
                        , bcrMae = mae actual medians
                        , bcrBaselineMae = mae actual baseline
                        , bcrCrps = crps
                        , bcrCoverage = coverage intervals80 actual
                        , bcrProbabilistic = cfvProbabilistic view
                        }
                shortfallActual =
                    any (<= minor (fsFloor spec)) (bcActual backtestCase)
            in
                ( result
                , medians
                , lrShortfallProbability (cfvLiquidity view)
                , shortfallActual
                )
        lastMaybe = \case
            [] -> Nothing
            xs -> Just (last xs)
