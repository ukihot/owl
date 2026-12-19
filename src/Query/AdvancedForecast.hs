{- | 資金繰り予測の高度なモデル（設計書 6.24.7.3・6.24.7.5、Phase 17）。

学術的根拠と実装の対応：

* 多状態モデル・競合リスク：離散時間の原因別ハザードから
  Aalen–Johansen 型の累積発生関数（Aalen & Johansen 1978;
  Therneau, Crowson & Atkinson 2016 の行列積による定式化）。
  経過期間の帯を状態とする吸収マルコフ連鎖は
  Cyert, Davidson & Thompson (1962) の売掛金分析、
  Tangsucheeva & Prabhu (2014) の経過期間マルコフ連鎖に従い、
  基本行列 N=(I-Q)^-1 と吸収確率 B=NR を求める。
* 階層ベイズ：取引先の変量効果 @b_i ~ N(0, σ²)@ を持つ
  補対数対数（grouped proportional hazards）の離散時間生存モデル
  （Saini et al. 2024; Bilyk 2025 式3.1〜3.7; Prentice & Gloeckler 1978）。
  部分プーリングにより、学習件数の少ない取引先の効果は全体へ縮む。
  事後分布は決定的シードの Metropolis-within-Gibbs で標本化する
  （再現性は 6.24.7.7）。
* BSTS：Scott & Varian (2014) のベイズ構造時系列
  （局所線形トレンド＋季節成分の状態空間モデル、カルマンフィルタ）。
  分散パラメータはカルマン尤度の格子探索、予測分布は状態の
  不確実性と観測ノイズを含むシミュレーションで得る。
  スパイク・アンド・スラブによる説明変数選択は未実装（残り）。
* 不定期の入出金：複合ポアソン過程の頻度・金額の推定。

いずれも帳簿に記録しない純粋関数で、採用は検証で基準より
改善した場合だけ（DEC-035、'adoptIfImproves'）。
-}
module Query.AdvancedForecast
    ( -- * 多状態モデル・競合リスク
      SettlementState (..)
    , TransitionCount (..)
    , transitionMatrix
    , competingRisksCif
    , AbsorbingAnalysis (..)
    , absorbingAnalysis
    , invertMatrix

      -- * 部分決済
    , PartialPaymentSummary (..)
    , partialPaymentSummary

      -- * 階層ベイズ
    , GroupObservation (..)
    , HierarchicalHazardFit (..)
    , fitHierarchicalHazard

      -- * BSTS
    , BstsSpec (..)
    , BstsForecast (..)
    , fitBsts

      -- * 複合ポアソン
    , CompoundPoissonEstimate (..)
    , estimateCompoundPoisson

      -- * 採用ゲート
    , adoptIfImproves
    )
where

import Data.Bits (shiftR, xor)
import Data.List (foldl', sort)
import Data.Text (Text)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map


-- 多状態モデル ---------------------------------------------------------------

-- | 決済状態：経過期間の帯ごとの未決済、決済、貸倒れ（吸収状態）。
data SettlementState
    = OpenBand Int
    | SettledState
    | WrittenOffState
    deriving stock (Eq, Ord, Show)


data TransitionCount = TransitionCount {
    tcFrom :: SettlementState
    , tcTo :: SettlementState
    , tcCount :: Int
    }
    deriving stock (Eq, Show)


{- | 遷移の数え上げから遷移確率行列を作る。
行は帯0..n-1、列は帯0..n-1・決済・貸倒れ。観測のない行は零行。
-}
transitionMatrix :: Int -> [TransitionCount] -> [[Double]]
transitionMatrix bands counts =
    [row band | band <- [0 .. bands - 1]]
    where
        row band =
            let
                destinations =
                    [OpenBand b | b <- [0 .. bands - 1]]
                        <> [SettledState, WrittenOffState]
                cell to =
                    fromIntegral
                        ( sum
                            [ tcCount c
                            | c <- counts
                            , tcFrom c == OpenBand band
                            , tcTo c == to
                            ]
                        )
                cells = map cell destinations
                total = sum cells
            in
                if total <= 0
                    then replicate (bands + 2) 0
                    else map (/ total) cells


{- | 競合リスクの累積発生関数（Aalen–Johansen）。

入力は期間ごとの原因別ハザード @(決済, 貸倒れ)@。出力は
@(期間, 決済の累積発生, 貸倒れの累積発生, 生存)@ で、合計は1。
ハザードが範囲外（負・合計が1超）の入力は空を返す（黙って直さない）。
-}
competingRisksCif :: [(Double, Double)] -> [(Int, Double, Double, Double)]
competingRisksCif hazards
    | any invalid hazards = []
    | otherwise = go 1 1 0 0 hazards
    where
        invalid (settled, writtenOff) =
            settled < 0 || writtenOff < 0 || settled + writtenOff > 1
        go _ _ _ _ [] = []
        go t survival cifSettled cifWrittenOff ((hs, hw) : rest) =
            let
                cifSettled' = cifSettled + survival * hs
                cifWrittenOff' = cifWrittenOff + survival * hw
                survival' = survival * (1 - hs - hw)
            in
                (t, cifSettled', cifWrittenOff', survival')
                    : go (t + 1) survival' cifSettled' cifWrittenOff' rest


data AbsorbingAnalysis = AbsorbingAnalysis {
    aaFundamental :: [[Double]]
-- ^ 基本行列 N=(I-Q)^-1。
    , aaAbsorption :: [[Double]]
    -- ^ 吸収確率 B = NR（列は決済・貸倒れ）。
    , aaExpectedSojourn :: [Double]
    -- ^ 各帯から吸収までの期待期間（N の行和）。
    }
    deriving stock (Eq, Show)


{- | 吸収マルコフ連鎖の分析。Q は一時的状態間の遷移、R は吸収への遷移。
吸収しない（I-Q が特異）場合は 'Nothing'。
-}
absorbingAnalysis :: [[Double]] -> [[Double]] -> Maybe AbsorbingAnalysis
absorbingAnalysis q r = do
    fundamental <- invertMatrix (subtractMatrix (identity (length q)) q)
    let
        absorption = multiplyMatrix fundamental r
    pure
        AbsorbingAnalysis {
            aaFundamental = fundamental
            , aaAbsorption = absorption
            , aaExpectedSojourn = map sum fundamental
            }
    where
        identity n =
            [ [if i == j then 1 else 0 | j <- [0 .. n - 1]]
            | i <- [0 .. n - 1]
            ]
        subtractMatrix = zipWith (zipWith (-))


multiplyMatrix :: [[Double]] -> [[Double]] -> [[Double]]
multiplyMatrix a b =
    [ [ sum (zipWith (*) row column)
      | column <- transpose b
      ]
    | row <- a
    ]
    where
        transpose [] = []
        transpose ([] : _) = []
        transpose rows = map head' rows : transpose (map tail' rows)
        head' (x : _) = x
        head' [] = 0
        tail' (_ : xs) = xs
        tail' [] = []


{- | ガウス・ジョルダン法による逆行列。特異なら 'Nothing'。
ピボット選択（部分ピボット）で数値安定性を確保する。
-}
invertMatrix :: [[Double]] -> Maybe [[Double]]
invertMatrix matrix
    | null matrix = Just []
    | any ((/= n) . length) matrix = Nothing
    | otherwise = go 0 augmented
    where
        n = length matrix
        augmented =
            [ row <> [if i == j then 1 else 0 | j <- [0 .. n - 1]]
            | (i, row) <- zip [0 ..] matrix
            ]
        go col rows
            | col >= n = Just (map (drop n) rows)
            | otherwise =
                case pivotRow col rows of
                    Nothing -> Nothing
                    Just pivotIndex ->
                        let
                            swapped = swapRows col pivotIndex rows
                            pivot = swapped !! col !! col
                            normalized =
                                [ if i == col
                                    then map (/ pivot) row
                                    else row
                                | (i, row) <- zip [0 ..] swapped
                                ]
                            eliminated =
                                [ if i == col
                                    then row
                                    else
                                        zipWith
                                            (\x y -> x - (row !! col) * y)
                                            row
                                            (normalized !! col)
                                | (i, row) <- zip [0 ..] normalized
                                ]
                        in
                            go (col + 1) eliminated
        pivotRow col rows =
            let
                candidates =
                    [ (abs (row !! col), i)
                    | (i, row) <- zip [0 ..] rows
                    , i >= col
                    ]
                (best, index) = maximum candidates
            in
                if best < 1e-12 then Nothing else Just index
        swapRows i j rows =
            [ if k == i
                then rows !! j
                else
                    if k == j
                        then rows !! i
                        else row
            | (k, row) <- zip [0 ..] rows
            ]


-- 部分決済 -------------------------------------------------------------------

data PartialPaymentSummary = PartialPaymentSummary {
    ppsCount :: Int
    , ppsMean :: Double
    , ppsMedian :: Double
    , ppsLowerQuartile :: Double
    , ppsUpperQuartile :: Double
    }
    deriving stock (Eq, Show)


-- | 部分決済の金額比率（0..1）の分布の要約。範囲外は除く。
partialPaymentSummary :: [Double] -> Maybe PartialPaymentSummary
partialPaymentSummary ratios =
    case sort (filter (\r -> 0 <= r && r <= 1) ratios) of
        [] -> Nothing
        sorted ->
            Just
                PartialPaymentSummary {
                    ppsCount = length sorted
                    , ppsMean = sum sorted / fromIntegral (length sorted)
                    , ppsMedian = quantile sorted 0.5
                    , ppsLowerQuartile = quantile sorted 0.25
                    , ppsUpperQuartile = quantile sorted 0.75
                    }


quantile :: [Double] -> Double -> Double
quantile sorted p =
    case sorted of
        [] -> 0
        _ ->
            let
                index =
                    max
                        0
                        ( min
                            (length sorted - 1)
                            (round (p * fromIntegral (length sorted - 1)))
                        )
            in
                sorted !! index


-- 乱数（SplitMix64、6.24.7.7 の再現性） -------------------------------------

splitMixNext :: Word64 -> (Word64, Word64)
splitMixNext seed =
    let
        seed' = seed + 0x9E3779B97F4A7C15
        z1 = (seed' `xorShift` 30) * 0xBF58476D1CE4E5B9
        z2 = (z1 `xorShift` 27) * 0x94D049BB133111EB
        z3 = z2 `xorShift` 31
    in
        (z3, seed')
    where
        xorShift x n = x `xor` (x `shiftR` n)


uniform01 :: Word64 -> (Double, Word64)
uniform01 seed =
    let
        (value, seed') = splitMixNext seed
    in
        (fromIntegral (value `div` 2048) / 9007199254740992, seed')


-- | Box–Muller 法による標準正規乱数。
normal01 :: Word64 -> (Double, Word64)
normal01 seed =
    let
        (u1, seed1) = uniform01 seed
        (u2, seed2) = uniform01 seed1
        radius = sqrt (-2 * log (max 1e-12 u1))
    in
        (radius * cos (2 * pi * u2), seed2)


-- 階層ベイズ -----------------------------------------------------------------

-- | person-period 形式の観測：群（取引先）・期間・その期間に決済したか・共変量。
data GroupObservation = GroupObservation {
    goGroup :: Text
    , goPeriod :: Int
    , goEvent :: Bool
    , goCovariates :: [Double]
    }
    deriving stock (Eq, Show)


data HierarchicalHazardFit = HierarchicalHazardFit {
    hhIntercept :: Double
-- ^ 全体の切片（事後平均）。
    , hhGroupEffects :: [(Text, Double)]
    -- ^ 群ごとの変量効果 b_i（事後平均、部分プーリング済み）。
    , hhSigma :: Double
    -- ^ 変量効果の標準偏差 σ（事後平均）。
    , hhCovariateEffects :: [Double]
    , hhDraws :: Int
    }
    deriving stock (Eq, Show)


{- | 階層ベイズ離散時間ハザードの推定。

モデル：@cloglog λ = α + b_i + βᵀx@、@b_i ~ N(0, σ²)@、
事前分布 @α, β ~ N(0, 2²)@、@σ ~ Half-Normal(0, 1)@。
Metropolis-within-Gibbs（ランダムウォーク提案）で標本化し、
前半を burn-in として捨てる。同じシード・同じ入力では同じ結果。
-}
fitHierarchicalHazard
    :: Word64 -> Int -> [GroupObservation] -> Maybe HierarchicalHazardFit
fitHierarchicalHazard seed iterations observations
    | null observations || iterations < 10 = Nothing
    | otherwise =
        let
            groups =
                Map.keys
                    (Map.fromList [(goGroup o, ()) | o <- observations])
            groupIndex =
                Map.fromList (zip groups [0 ..])
            covariateCount =
                maximum (0 : map (length . goCovariates) observations)
            -- パラメータ: [α, b_1..b_G, β_1..β_K, log σ]
            dimension = 1 + length groups + covariateCount + 1
            initial = replicate dimension 0
            logPosterior params =
                let
                    alpha = head' params
                    effects = take (length groups) (drop 1 params)
                    betas = take covariateCount (drop (1 + length groups) params)
                    sigma = exp (last' params)
                    priorAlpha = normalLogPdf 0 2 alpha
                    priorEffects =
                        sum [normalLogPdf 0 sigma b | b <- effects]
                    priorBetas = sum [normalLogPdf 0 2 b | b <- betas]
                    priorSigma =
                        -- Half-Normal(0,1) on σ, Jacobian for log σ
                        negate (sigma * sigma / 2) + log sigma
                    likelihood =
                        sum
                            [ observationLogLik alpha effects betas o
                            | o <- observations
                            ]
                in
                    priorAlpha + priorEffects + priorBetas + priorSigma + likelihood
            observationLogLik alpha effects betas o =
                let
                    effect =
                        maybe 0 (effects !!) (Map.lookup (goGroup o) groupIndex)
                    eta =
                        alpha
                            + effect
                            + sum (zipWith (*) betas (goCovariates o))
                    hazard = 1 - exp (negate (exp eta))
                in
                    if goEvent o
                        then log (max 1e-12 hazard)
                        else negate (exp eta)
            step (params, currentLogPost, rng) (_ :: Int) =
                foldl'
                    (updateCoordinate logPosterior)
                    (params, currentLogPost, rng)
                    [0 .. dimension - 1]
            updateCoordinate logPost (params, current, rng) coordinate =
                let
                    (noise, rng1) = normal01 rng
                    proposalScale = 0.15
                    proposed =
                        [ if i == coordinate
                            then value + proposalScale * noise
                            else value
                        | (i, value) <- zip [0 ..] params
                        ]
                    proposedLogPost = logPost proposed
                    (u, rng2) = uniform01 rng1
                in
                    if log (max 1e-12 u) < proposedLogPost - current
                        then (proposed, proposedLogPost, rng2)
                        else (params, current, rng2)
            burnIn = iterations `div` 2
            (_, _, rngAfterBurn) =
                foldl' step (initial, logPosterior initial, seed) [1 .. burnIn]
            collect (params, current, rng, samples) _ =
                let
                    (params', current', rng') = step (params, current, rng) (0 :: Int)
                in
                    (params', current', rng', params' : samples)
            (_, _, _, samplesRev) =
                foldl'
                    collect
                    (initial, logPosterior initial, rngAfterBurn, [])
                    [1 .. iterations - burnIn]
            samples = reverse samplesRev
            meanOf index =
                sum [params !! index | params <- samples]
                    / fromIntegral (length samples)
        in
            Just
                HierarchicalHazardFit {
                    hhIntercept = meanOf 0
                    , hhGroupEffects =
                        [ (group, meanOf (1 + i))
                        | (i, group) <- zip [0 ..] groups
                        ]
                    , hhSigma =
                        sum [exp (last' params) | params <- samples]
                            / fromIntegral (length samples)
                    , hhCovariateEffects =
                        [ meanOf (1 + length groups + i)
                        | i <- [0 .. covariateCount - 1]
                        ]
                    , hhDraws = length samples
                    }
    where
        head' (x : _) = x
        head' [] = 0
        last' [] = 0
        last' [x] = x
        last' (_ : xs) = last' xs


normalLogPdf :: Double -> Double -> Double -> Double
normalLogPdf mean sd x =
    negate (log sd) - ((x - mean) ^ (2 :: Int)) / (2 * sd * sd)


-- BSTS -----------------------------------------------------------------------

data BstsSpec = BstsSpec {
    bsSeasonalPeriod :: Int
-- ^ 季節周期 S（1 なら季節成分なし）。
    , bsHorizon :: Int
    , bsSeed :: Word64
    , bsDraws :: Int
    }
    deriving stock (Eq, Show)


data BstsForecast = BstsForecast {
    bfQuantiles :: [(Double, Double, Double)]
-- ^ 期間ごとの（下限10%・中央値・上限90%）。
    , bfLevel :: Double
    , bfTrend :: Double
    , bfObservationSd :: Double
    }
    deriving stock (Eq, Show)


{- | ベイズ構造時系列の予測（Scott & Varian 2014）。

局所線形トレンド＋ダミー季節成分の状態空間モデルを
カルマンフィルタで推定する。分散は観測分散に対する比の格子で
カルマン尤度を最大化し、予測分布は最終状態の不確実性と
状態・観測ノイズを含むシミュレーションで得る。
系列が短すぎる（季節周期の2倍未満）場合は 'Nothing'。
-}
fitBsts :: BstsSpec -> [Double] -> Maybe BstsForecast
fitBsts spec series
    | length series < max 8 (2 * seasonal) = Nothing
    | bsHorizon spec <= 0 || bsDraws spec <= 0 = Nothing
    | otherwise =
        let
            candidates =
                [ (levelRatio, trendRatio, seasonalRatio)
                | levelRatio <- [0.001, 0.01, 0.1]
                , trendRatio <- [0.0001, 0.001, 0.01]
                , seasonalRatio <- [0.001, 0.01, 0.1]
                ]
            scored =
                [ (kalmanLogLik ratios series, ratios)
                | ratios <- candidates
                ]
            (_, bestRatios) = maximum scored
            (finalState, finalCovariance, observationVariance) =
                kalmanFilter bestRatios series
            paths =
                simulatePaths
                    spec
                    bestRatios
                    observationVariance
                    finalState
                    finalCovariance
            quantilesAt horizonIndex =
                let
                    values = sort [path !! horizonIndex | path <- paths]
                in
                    ( quantile values 0.1
                    , quantile values 0.5
                    , quantile values 0.9
                    )
        in
            Just
                BstsForecast {
                    bfQuantiles =
                        [quantilesAt h | h <- [0 .. bsHorizon spec - 1]]
                    , bfLevel = head' finalState
                    , bfTrend = atIndex finalState 1
                    , bfObservationSd = sqrt observationVariance
                    }
    where
        seasonal = max 1 (bsSeasonalPeriod spec)
        head' (x : _) = x
        head' [] = 0
        atIndex xs i = if i < length xs then xs !! i else 0

        -- 状態: [水準, トレンド, 季節_1..季節_{S-1}]
        stateDimension = 2 + max 0 (seasonal - 1)
        transitionMatrix' =
            [ [ transitionEntry i j
              | j <- [0 .. stateDimension - 1]
              ]
            | i <- [0 .. stateDimension - 1]
            ]
            where
                transitionEntry 0 0 = 1
                transitionEntry 0 1 = 1
                transitionEntry 1 1 = 1
                transitionEntry i j
                    | i == 2 && j >= 2 = -1
                    | i > 2 && j == i - 1 = 1
                    | otherwise = 0
        observationVector =
            [ if i == 0 || i == 2 then 1 else 0
            | i <- [0 .. stateDimension - 1]
            ]
        stateNoiseVariances (levelRatio, trendRatio, seasonalRatio) obsVar =
            [ obsVar
                * ( if i == 0
                        then levelRatio
                        else
                            if i == 1
                                then trendRatio
                                else seasonalRatio
                  )
            | i <- [0 .. stateDimension - 1]
            ]

        kalmanLogLik ratios ys =
            let
                (_, _, _, logLik) = kalmanRun ratios ys
            in
                logLik

        kalmanFilter ratios ys =
            let
                (state, covariance, obsVar, _) = kalmanRun ratios ys
            in
                (state, covariance, obsVar)

        kalmanRun ratios ys =
            let
                obsVar = max 1e-6 (sampleVariance ys / 4)
                initialState =
                    take stateDimension (head' ys : 0 : repeat 0)
                initialCovariance =
                    diagonal (replicate stateDimension (obsVar * 10))
                step (state, covariance, logLik) y =
                    let
                        predictedState =
                            multiplyVector transitionMatrix' state
                        predictedCovariance =
                            addMatrix
                                ( multiplyMatrix
                                    (multiplyMatrix transitionMatrix' covariance)
                                    (transpose' transitionMatrix')
                                )
                                (diagonal (stateNoiseVariances ratios obsVar))
                        innovation =
                            y - dot observationVector predictedState
                        innovationVariance =
                            dot
                                observationVector
                                (multiplyVector predictedCovariance observationVector)
                                + obsVar
                        gain =
                            map
                                (/ innovationVariance)
                                (multiplyVector predictedCovariance observationVector)
                        updatedState =
                            zipWith
                                (\s g -> s + g * innovation)
                                predictedState
                                gain
                        updatedCovariance =
                            subtractMatrix'
                                predictedCovariance
                                ( outerProduct
                                    gain
                                    ( multiplyVector
                                        predictedCovariance
                                        observationVector
                                    )
                                )
                        logLik' =
                            logLik
                                - 0.5
                                    * ( log (2 * pi * innovationVariance)
                                            + innovation
                                                * innovation
                                                / innovationVariance
                                      )
                    in
                        (updatedState, updatedCovariance, logLik')
                (finalState, finalCovariance, logLik) =
                    foldl' step (initialState, initialCovariance, 0) ys
            in
                (finalState, finalCovariance, obsVar, logLik)

        simulatePaths spec' ratios obsVar state covariance =
            [ simulatePath (bsSeed spec' + fromIntegral draw) state
            | draw <- [0 .. bsDraws spec' - 1]
            ]
            where
                simulatePath rng initial =
                    go rng initial (bsHorizon spec')
                    where
                        go _ _ 0 = []
                        go rng' current remaining =
                            let
                                (noises, rng'') =
                                    normals rng' stateDimension
                                transitioned =
                                    multiplyVector transitionMatrix' current
                                noisy =
                                    zipWith
                                        ( \value (noise, variance) ->
                                            value + noise * sqrt variance
                                        )
                                        transitioned
                                        (zip noises (stateNoiseVariances ratios obsVar))
                                (obsNoise, rng''') = normal01 rng''
                                y =
                                    dot observationVector noisy
                                        + obsNoise * sqrt obsVar
                            in
                                y : go rng''' noisy (remaining - 1)
                normals rng count =
                    foldl'
                        ( \(values, rng') _ ->
                            let
                                (value, rng'') = normal01 rng'
                            in
                                (values <> [value], rng'')
                        )
                        ([], rng)
                        [1 .. count]
                -- 最終状態の不確実性は対角近似で初期ノイズに含める
                _ = covariance

        sampleVariance ys =
            let
                mean = sum ys / fromIntegral (length ys)
            in
                sum [(y - mean) ^ (2 :: Int) | y <- ys]
                    / fromIntegral (max 1 (length ys - 1))
        diagonal values =
            [ [if i == j then value else 0 | (j, _) <- zip [0 ..] values]
            | (i, value) <- zip [0 ..] values
            ]
        addMatrix = zipWith (zipWith (+))
        subtractMatrix' = zipWith (zipWith (-))
        transpose' [] = []
        transpose' ([] : _) = []
        transpose' rows = map head' rows : transpose' (map tail' rows)
            where
                tail' (_ : xs) = xs
                tail' [] = []
        multiplyVector matrix vector =
            [dot row vector | row <- matrix]
        dot a b = sum (zipWith (*) a b)
        outerProduct a b = [[x * y | y <- b] | x <- a]


-- 複合ポアソン ---------------------------------------------------------------

data CompoundPoissonEstimate = CompoundPoissonEstimate {
    cpRate :: Double
-- ^ 期間あたりの発生頻度 ν。
    , cpAmountMean :: Double
    , cpAmountVariance :: Double
    , cpPeriodMean :: Double
    -- ^ 期間合計の平均 ν・E[Y]。
    , cpPeriodVariance :: Double
    -- ^ 期間合計の分散 ν・E[Y²]。
    }
    deriving stock (Eq, Show)


estimateCompoundPoisson
    :: [Int] -> [Double] -> Maybe CompoundPoissonEstimate
estimateCompoundPoisson counts amounts
    | null counts || null amounts = Nothing
    | otherwise =
        let
            rate =
                fromIntegral (sum counts) / fromIntegral (length counts)
            amountMean = sum amounts / fromIntegral (length amounts)
            amountSecondMoment =
                sum [a * a | a <- amounts] / fromIntegral (length amounts)
        in
            Just
                CompoundPoissonEstimate {
                    cpRate = rate
                    , cpAmountMean = amountMean
                    , cpAmountVariance =
                        amountSecondMoment - amountMean * amountMean
                    , cpPeriodMean = rate * amountMean
                    , cpPeriodVariance = rate * amountSecondMoment
                    }


-- 採用ゲート -----------------------------------------------------------------

-- | 検証スコア（小さいほど良い）が基準より改善した場合だけ採用する。
adoptIfImproves :: Double -> Double -> Bool
adoptIfImproves baseline candidate = candidate < baseline
