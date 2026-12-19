-- | 予算・費用配賦（設計書 6.24.5・6.24.6、MG14・MG15）のテスト。
module Domain.BudgetAllocationSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromJust)
import Data.Ratio ((%))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec
import Test.QuickCheck hiding (reason)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId)
import Domain.Ledger.Journal (emptyLedger)
import Domain.Management
import Domain.Management.Tags
import Domain.Master.JournalTemplate (emptyJournalTemplates)
import Domain.Master.Office (emptyOffices)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Reason (Reason)
import Query.BudgetVarianceView
import Support.Fixtures (mkId, reason)


budget1 :: BudgetId
budget1 = mkId 710001


alloc1 :: AllocationId
alloc1 = mkId 710101


acctRent, acctAlloc :: AccountId
acctRent = mkId 710201
acctAlloc = mkId 710202


deptA, deptB, deptC :: DepartmentId
deptA = mkId 710301
deptB = mkId 710302
deptC = mkId 710303


tagsA, tagsB, tagsC :: LineTags
tagsA = emptyLineTags {tagDepartment = Just deptA}
tagsB = emptyLineTags {tagDepartment = Just deptB}
tagsC = emptyLineTags {tagDepartment = Just deptC}


jan, feb :: PeriodKey
jan = fromJust (mkPeriodKey 2026 1)
feb = fromJust (mkPeriodKey 2026 2)


edition1 :: BudgetEdition
edition1 =
    BudgetEdition {
        beLabel = "当初"
        , beReason = reason "年度計画"
        , beCells =
            Map.fromList
                [ (BudgetCellKey acctRent jan tagsA, Money JPY 100000)
                , (BudgetCellKey acctRent feb tagsA, Money JPY 100000)
                ]
        }


ctx :: ManagementContext
ctx =
    ManagementContext {
        managementOffices = emptyOffices
        , managementLedger = emptyLedger
        , managementTemplates = emptyJournalTemplates
        , managementPeriodOf = const (error "unused")
        }


rule :: AllocationRule
rule =
    mkAllocationRule
        alloc1
        ( Map.singleton
            (fromGregorian 2026 1 1)
            AllocationVersion {
                avEffectiveFrom = fromGregorian 2026 1 1
                , avSourceAccount = acctRent
                , avSourceTags = emptyLineTags
                , avTargets = tagsA :| [tagsB, tagsC]
                , avBasis = AreaBasis
                , avPresentation = ReclassifyAllocation acctAlloc
                }
        )


basis :: [BasisValue]
basis =
    [ BasisValue tagsA 50 "面積表" (fromGregorian 2026 1 1)
    , BasisValue tagsB 30 "面積表" (fromGregorian 2026 1 1)
    , BasisValue tagsC 20 "面積表" (fromGregorian 2026 1 1)
    ]


spec :: Spec
spec = do
    describe "PeriodKey" $ do
        it "月は1..12だけ" $ do
            mkPeriodKey 2026 0 `shouldBe` Nothing
            mkPeriodKey 2026 13 `shouldBe` Nothing
            mkPeriodKey 2026 12 `shouldSatisfy` (/= Nothing)
        it "日から年月を取り、順序は年月順" $ do
            periodKeyOfDay (fromGregorian 2026 2 3) `shouldBe` feb
            jan < feb `shouldBe` True
            periodKeyYear jan `shouldBe` 2026
            periodKeyMonth jan `shouldBe` 1

    describe "予算の版（6.24.5）" $ do
        it "初版で予算を作り、修正版は追記される" $ do
            let
                Right evs1 =
                    decide
                        ctx
                        (RecordBudgetEdition budget1 (FiscalYearId "FY2026") edition1)
                        emptyManagement
                state1 = foldl applyEvent emptyManagement evs1
                edition2 = edition1 {beLabel = "修正", beReason = reason "見直し"}
                Right evs2 =
                    decide
                        ctx
                        (RecordBudgetEdition budget1 (FiscalYearId "FY2026") edition2)
                        state1
                state2 = foldl applyEvent state1 evs2
            fmap (length . budgetEditions) (findBudget budget1 state2) `shouldBe` Just 2
            fmap budgetFiscalYear (findBudget budget1 state2)
                `shouldBe` Just (FiscalYearId "FY2026")
        it "空の版名は拒否する" $
            decide
                ctx
                (RecordBudgetEdition budget1 (FiscalYearId "FY2026") edition1 {beLabel = " "})
                emptyManagement
                `shouldSatisfy` isLeft
        it "会計年度が食い違う版は拒否する" $ do
            let
                Right evs =
                    decide
                        ctx
                        (RecordBudgetEdition budget1 (FiscalYearId "FY2026") edition1)
                        emptyManagement
                state = foldl applyEvent emptyManagement evs
            decide
                ctx
                (RecordBudgetEdition budget1 (FiscalYearId "FY2027") edition1)
                state
                `shouldSatisfy` isLeft

    describe "配賦額の計算（MG14）" $ do
        it "基準の割合で配り、合計が配賦元に一致する" $ do
            let
                Right result =
                    calculateAllocation rule (fromGregorian 2026 1 15) jan 100001 basis
            map alAmount (arLines result) `shouldBe` [50001, 30000, 20000]
            sum (map alAmount (arLines result)) `shouldBe` 100001
            map alExact (arLines result)
                `shouldBe` [100001 % 2, 300003 % 10, 100001 % 5]
        it "端数は小数部の大きい順、同順位は配賦先の順" $ do
            let
                equalBasis =
                    [ BasisValue t 1 "人数" (fromGregorian 2026 1 1)
                    | t <- [tagsC, tagsA, tagsB]
                    ]
                Right result =
                    calculateAllocation rule (fromGregorian 2026 1 15) jan 10 equalBasis
            map alAmount (arLines result) `shouldBe` [4, 3, 3]
            map alRemainderBonus (arLines result) `shouldBe` [True, False, False]
        it "基準が0の配賦先は0になる" $ do
            let
                zeroBasis =
                    [ BasisValue tagsA 1 "面積" (fromGregorian 2026 1 1)
                    , BasisValue tagsB 0 "面積" (fromGregorian 2026 1 1)
                    , BasisValue tagsC 0 "面積" (fromGregorian 2026 1 1)
                    ]
                Right result =
                    calculateAllocation rule (fromGregorian 2026 1 15) jan 999 zeroBasis
            map alAmount (arLines result) `shouldBe` [999, 0, 0]
        it "基準の合計が0なら拒否する" $
            calculateAllocation
                rule
                (fromGregorian 2026 1 15)
                jan
                100
                [BasisValue t 0 "x" (fromGregorian 2026 1 1) | t <- [tagsA, tagsB, tagsC]]
                `shouldSatisfy` isLeft
        it "負の基準・欠けた基準・負の配賦元は拒否する" $ do
            calculateAllocation
                rule
                (fromGregorian 2026 1 15)
                jan
                100
                (BasisValue tagsA (-1) "x" (fromGregorian 2026 1 1) : drop 1 basis)
                `shouldSatisfy` isLeft
            calculateAllocation rule (fromGregorian 2026 1 15) jan 100 (take 2 basis)
                `shouldSatisfy` isLeft
            calculateAllocation rule (fromGregorian 2026 1 15) jan (-100) basis
                `shouldSatisfy` isLeft
        it "適用開始日より前は版がなく拒否する" $
            calculateAllocation rule (fromGregorian 2025 12 31) jan 100 basis
                `shouldSatisfy` isLeft
        it "性質：合計一致・非負・丸める前との差は1未満" $
            property $ \(NonNegative amount) (weights :: [NonNegative Int]) ->
                let
                    ws = take 3 (map getNonNegative weights <> repeat 1)
                in
                    sum ws > 0 ==>
                        let
                            bs =
                                [ BasisValue t (fromIntegral w) "x" (fromGregorian 2026 1 1)
                                | (t, w) <- zip [tagsA, tagsB, tagsC] ws
                                ]
                        in
                            case calculateAllocation
                                rule
                                (fromGregorian 2026 1 15)
                                jan
                                amount
                                bs of
                                Left _ -> False
                                Right result ->
                                    sum (map alAmount (arLines result)) == amount
                                        && all (>= 0) (map alAmount (arLines result))
                                        && all
                                            ( \l ->
                                                abs
                                                    ( fromInteger (alAmount l)
                                                        - alExact l
                                                    )
                                                    < 1
                                            )
                                            (arLines result)

    describe "配賦規則の版" $ do
        it "版を採用し、適用日で引ける" $ do
            let
                version = head (Map.elems (allocationVersions rule))
                Right evs =
                    decide ctx (AdoptAllocationVersion alloc1 version) emptyManagement
                state = foldl applyEvent emptyManagement evs
            fmap allocationId (findAllocation alloc1 state) `shouldBe` Just alloc1
            allocationVersionAt (fromGregorian 2026 6 1) rule
                `shouldBe` Just version
            allocationVersionAt (fromGregorian 2025 1 1) rule `shouldBe` Nothing
        it "配賦先の重複は拒否する" $ do
            let
                version =
                    (head (Map.elems (allocationVersions rule))) {
                        avTargets = tagsA :| [tagsA]
                        }
            decide ctx (AdoptAllocationVersion alloc1 version) emptyManagement
                `shouldSatisfy` isLeft

    describe "予算予実（BudgetVarianceView）" $ do
        it "実績がなければ差異は予算の負、比率は-1" $ do
            let
                Right evs =
                    decide
                        ctx
                        (RecordBudgetEdition budget1 (FiscalYearId "FY2026") edition1)
                        emptyManagement
                state = foldl applyEvent emptyManagement evs
                view = budgetVarianceView state emptyLedger budget1 Nothing False
            fmap (length . bvvRows) view `shouldBe` Just 2
            fmap (map bvrVariance . bvvRows) view
                `shouldBe` Just [Money JPY (-100000), Money JPY (-100000)]
            fmap (map bvrRatio . bvvRows) view `shouldBe` Just [Just (-1), Just (-1)]
        it "予算がなければNothing" $
            budgetVarianceView emptyManagement emptyLedger budget1 Nothing False
                `shouldBe` Nothing


isLeft :: Either a b -> Bool
isLeft = either (const True) (const False)
