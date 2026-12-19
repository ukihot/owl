-- | 確率的資金繰り予測（設計書 6.24.7）のテスト。
module Query.ForecastSpec (spec) where

import Data.List (foldl')
import Test.Hspec
import Test.QuickCheck

import Query.Forecast
import Support.Fixtures (day, yen)


obs :: Int -> Bool -> SettlementObservation
obs duration settled =
    SettlementObservation {
        soId = "x"
        , soCounterparty = Nothing
        , soAmount = 100000
        , soDuration = duration
        , soSettled = settled
        , soCovariates = []
        }


-- | 既知のハザードから決定的に生成した疑似データ（補対数対数・打切りあり）。
synthetic :: Int -> [SettlementObservation]
synthetic n =
    [ SettlementObservation {
        soId = "s"
        , soCounterparty = Nothing
        , soAmount = 100000
        , soDuration = duration
        , soSettled = settled
        , soCovariates = [x]
        }
    | i <- [1 .. n]
    , let
        x = if even i then 1 else 0
        (u, seed') = uniform01 (fromIntegral i * 2654435761)
        -- 真のモデル: eta = -2.2 + 0.4 * log t + 0.9 x、打切りは 60 日
        (duration, settled) = draw u x seed'
    ]
    where
        draw u0 x seed0 = go 1 u0 seed0
            where
                go t u seed
                    | t > 60 = (60, False)
                    | u < hazard t = (t, True)
                    | otherwise = let (u', seed') = uniform01 seed in go (t + 1) u' seed'
                hazard t = 1 - exp (negate (exp (-2.2 + 0.4 * log (fromIntegral t) + 0.9 * x)))


training :: [SettlementObservation]
training = synthetic 800


specForecast :: ForecastSpec
specForecast =
    ForecastSpec {
        fsBaseTx = Nothing
        , fsOrigin = day 2027 4 1
        , fsHorizon = 12
        , fsStep = WeekStep
        , fsFloor = yen 0
        , fsRuns = 2000
        , fsSeed = 42
        , fsModel = "settlement-dts/1"
        , fsLevels = [1 / 2, 4 / 5, 19 / 20]
        }


item :: Integer -> Int -> ForecastItem
item amount dueIn =
    ForecastItem {
        fiId = "item"
        , fiAmount = amount
        , fiAge = 10
        , fiDueIn = dueIn
        , fiCovariates = [0]
        , fiCounterparty = Nothing
        }


spec :: Spec
spec = do
    describe "Kaplan-Meier 推定" $ do
        it "教科書の数値例と一致する（打切りを含む）" $ do
            -- t=1: 5件中1件決済 S=0.8; t=2: 4件中1件決済・1件打切り S=0.6; t=3: 2件中1件 S=0.3
            let
                data' = [obs 1 True, obs 2 True, obs 2 False, obs 3 True, obs 5 False]
            map fst (kaplanMeier data') `shouldBe` [1, 2, 3]
            map snd (kaplanMeier data')
                `shouldSatisfy` (\values -> and (zipWith (\a b -> abs (a - b) < 1e-12) values [0.8, 0.6, 0.3]))

        it "性質：生存関数は単調非増加で [0,1] に入る" $
            property $
                forAll (listOf (choose (1, 30 :: Int))) $ \durations ->
                    forAll (vectorOf (length durations) arbitrary) $ \settledFlags ->
                        let
                            curve =
                                kaplanMeier
                                    (zipWith obs durations settledFlags)
                            values = map snd curve
                        in
                            cover 30 (not (null values)) "nonempty" $
                                all (\v -> 0 <= v && v <= 1) values
                                    && and (zipWith (>=) values (drop 1 values))

    describe "離散時間生存モデル（補対数対数・IRLS）" $ do
        it "既知のパラメータから生成した疑似データで共変量の効果を回復する" $ do
            case fitDiscreteSurvival training of
                Left e -> expectationFailure (show e)
                Right model -> do
                    fittedEvents model `shouldSatisfy` (> 300)
                    -- x=1 の方が早く決済する：S(20|x=1) < S(20|x=0)
                    survivalAt model 20 [1] `shouldSatisfy` (< survivalAt model 20 [0])
                    -- 真の S(20|x=0) は 0.01 前後。桁が合っていること
                    survivalAt model 20 [0] `shouldSatisfy` (\s -> 0.001 < s && s < 0.1)
                    settleWithin model 10 20 [0]
                        `shouldSatisfy` (\p -> 0 < p && p < 1)

        it "性質：ハザードと生存確率は [0,1]、生存は単調非増加" $ do
            case fitDiscreteSurvival training of
                Left e -> expectationFailure (show e)
                Right model -> do
                    let
                        hazards = [hazardAt model t [0] | t <- [1 .. 60]]
                        survivals = [survivalAt model t [0] | t <- [0 .. 60]]
                    all (\h -> 0 <= h && h <= 1) hazards `shouldBe` True
                    and (zipWith (>=) survivals (drop 1 survivals)) `shouldBe` True
                    expectedDuration model 365 [1]
                        `shouldSatisfy` (< expectedDuration model 365 [0])

        it "決済が一件もない学習データは推定しない" $
            fitDiscreteSurvival [obs 10 False, obs 20 False] `shouldSatisfy` isLeft'

    describe "モンテカルロ統合と流動性リスク" $ do
        it "同じ ForecastSpec から同じ結果になる（再現性）" $ do
            let
                run seed =
                    cashFlowForecast
                        specForecast {fsSeed = seed}
                        (yen 1000000)
                        (Just (day 2027 3 31))
                        training
                        [item 500000 2, item (-300000) 3]
                        [ScheduledFlow 4 (-100000) "家賃"]
            run 42 `shouldBe` run 42
            cfvProbabilistic (run 42) `shouldBe` True
            length (cfvBands (run 42)) `shouldBe` 12
            cfvBaseline (run 42) `shouldSatisfy` (not . null)

        it "資金不足の確率・CFaR・必要な流動性が整合する" $ do
            let
                view =
                    cashFlowForecast
                        specForecast
                        (yen 100000)
                        Nothing
                        training
                        [item (-500000) 1]
                        []
                risk = cfvLiquidity view
            lrShortfallProbability risk `shouldSatisfy` (\p -> 0 <= p && p <= 1)
            lrShortfallSE risk `shouldSatisfy` (>= 0)
            fst (lrWilson risk) `shouldSatisfy` (<= lrShortfallProbability risk)
            snd (lrWilson risk) `shouldSatisfy` (>= lrShortfallProbability risk)
            -- CFaR は下側分位点−中央値なので非正
            all ((<= 0) . snd) (lrCfar risk) `shouldBe` True
            all ((>= 0) . snd) (lrRequiredLiquidity risk) `shouldBe` True
            -- 初到達の累積確率は単調非減少で最終値は資金不足の確率に等しい
            let
                passage = map snd (lrFirstPassage risk)
            and (zipWith (<=) passage (drop 1 passage)) `shouldBe` True
            passage `shouldSatisfy` (\ps -> not (null ps) && last ps == lrShortfallProbability risk)

        it "期日を過ぎた債権は期日に回収されたものとして扱わない" $ do
            let
                view =
                    cashFlowForecast
                        specForecast {fsStep = DayStep}
                        (yen 0)
                        Nothing
                        training
                        [item 1000000 (-2)]
                        []
            -- 基準（期日ベース）では直ちに入るが、確率的予測の中央値は遅れる
            map snd (take 1 (cfvBaseline view)) `shouldBe` [1000000]
            map (qMedian . snd) (take 1 (cfvBands view))
                `shouldSatisfy` (\medians -> not (null medians) && all (< 1000000) medians)

        it "学習件数が不足すると確率的予測を出さず期日ベースだけを返す" $ do
            let
                view =
                    cashFlowForecast
                        specForecast
                        (yen 1000000)
                        Nothing
                        (synthetic 5)
                        [item 500000 2]
                        []
            cfvProbabilistic view `shouldBe` False
            cfvBands view `shouldBe` []
            cfvWarnings view `shouldSatisfy` (not . null)
            cfvBaseline view `shouldSatisfy` (not . null)

    describe "評価指標" $ do
        it "MAE・RMSE・MASE・Brier・Pinball・被覆率の既知の値" $ do
            mae [10, 20] [12, 18] `shouldBe` 2
            rmse [10, 20] [12, 18] `shouldBe` 2
            brier [0.5, 1] [True, True] `shouldBe` 0.125
            pinball 0.5 10 12 `shouldBe` 1
            coverage [(0, 10), (0, 5)] [5, 9] `shouldBe` 0.5
            mase 1 [10, 12, 14] [10, 12, 16] `shouldSatisfy` (> 0)

        it "CRPS は完全な予測で 0、ずれるほど大きい" $ do
            crpsSamples [10, 10, 10] 10 `shouldBe` 0
            crpsSamples [0, 20] 10 `shouldSatisfy` (> 0)

    describe "バックテスト（ローリングオリジン）" $ do
        it "基準より改善しないモデルは採用可能にしない" $ do
            let
                cases =
                    [ BacktestCase {
                        bcOrigin = day 2027 1 1
                        , bcSpec = specForecast {fsHorizon = 4}
                        , bcOpening = yen 1000000
                        , bcTraining = training
                        , bcItems = [item 500000 2]
                        , bcScheduled = []
                        , bcActual = [1000000, 1500000, 1500000, 1500000]
                        }
                    ]
                view = forecastValidation cases
            fvvCases view `shouldSatisfy` ((== 1) . length)
            fvvMae view `shouldSatisfy` (>= 0)
            fvvBaselineMae view `shouldSatisfy` (>= 0)
            -- 採用可否は改善の有無と一致する（改善しなければ既定にしない）
            fvvAdoptable view `shouldBe` fvvImprovesOnBaseline view

        it "空のバックテストは改善したことにしない" $ do
            let
                view = forecastValidation []
            fvvAdoptable view `shouldBe` False
            fvvImprovesOnBaseline view `shouldBe` False


isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False


_foldl'Unused :: [Int] -> Int
_foldl'Unused = foldl' (+) 0
