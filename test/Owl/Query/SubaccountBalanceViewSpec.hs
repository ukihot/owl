-- | 補助科目別残高（FR-MST-003, A10, MS6, AC-094）。
module Owl.Query.SubaccountBalanceViewSpec (spec) where

import Test.Hspec

import Owl.Domain.Book.Account hiding (applyEvent, decide)
import Owl.Domain.Ledger.Journal
import Owl.Query.SubaccountBalanceView
import Support.Fixtures
import Support.LedgerFixtures


sub1, sub2 :: SubaccountId
sub1 = mkId 1
sub2 = mkId 2


bankChart :: ChartState
bankChart =
    chartFrom
        (standardChart <> [AddSubaccount bank sub1 "01" "みずほ銀行", AddSubaccount bank sub2 "02" "三井住友銀行"])


deposit :: Maybe SubaccountId -> Integer -> DraftInput
deposit s n = draft (day 2027 2 1) "入金" [(line bank Debit n) {liSubaccount = s}, line sales Credit n]


-- | 1 番に口座 01 へ 300、2 番に口座 02 へ 200、3 番に補助科目なしで 50、4 番に口座 01 へ 40（3 月）。
ledger :: LedgerState
ledger =
    givenWith
        (ctxWith bankChart)
        ( posted (eid 1) (deposit (Just sub1) 300)
            <> posted (eid 2) (deposit (Just sub2) 200)
            <> posted (eid 3) (deposit Nothing 50)
            <> posted (eid 4) (deposit (Just sub1) 40) {diDate = day 2027 3 1}
        )


rows :: SubaccountBalanceView -> [(Maybe SubaccountId, Integer)]
rows = map (\r -> (balanceSubaccount r, balanceAmount r)) . balanceRows


spec :: Spec
spec = describe "subaccountBalanceView" $ do
    it "AC-094 MS6 補助科目ごとの残高と補助科目なしの残高を、科目の残高と照合する" $ do
        let
            v = subaccountBalanceView bankChart ledger bank (day 2027 12 31)
        rows v `shouldBe` [(Nothing, 50), (Just sub1, 340), (Just sub2, 200)]
        balanceAccountTotal v `shouldBe` 590
        sum (map snd (rows v)) `shouldBe` balanceAccountTotal v
        balanceReconciled v `shouldBe` True
    it "指定した会計日までの明細だけを集計する" $
        rows (subaccountBalanceView bankChart ledger bank (day 2027 2 28))
            `shouldBe` [(Nothing, 50), (Just sub1, 300), (Just sub2, 200)]
    it "残高の根拠として明細の識別子を示す" $
        map balanceLines (balanceRows (subaccountBalanceView bankChart ledger bank (day 2027 12 31)))
            `shouldBe` [[LineId (eid 3) 1], [LineId (eid 1) 1, LineId (eid 4) 1], [LineId (eid 2) 1]]
    it "取消した明細も取消の明細と合わせて零になる（経緯は根拠に残る）" $ do
        let
            l =
                givenWith
                    (ctxWith bankChart)
                    (posted (eid 1) (deposit (Just sub1) 300) <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why])
            v = subaccountBalanceView bankChart l bank (day 2027 12 31)
        rows v `shouldBe` [(Just sub1, 0), (Just sub2, 0)]
        map balanceLines (balanceRows v) `shouldBe` [[LineId (eid 1) 1, LineId (eid 2) 1], []]
        balanceReconciled v `shouldBe` True
    it "取引のない補助科目も残高零で示す（無効化したものを含む）" $ do
        let
            c =
                chartFrom
                    (standardChart <> [AddSubaccount bank sub1 "01" "みずほ銀行", DeactivateSubaccount bank sub1 why])
        rows (subaccountBalanceView c (givenWith (ctxWith c) []) bank (day 2027 12 31))
            `shouldBe` [(Just sub1, 0)]
    it "下書きは集計しない" $
        rows
            ( subaccountBalanceView
                bankChart
                (givenWith (ctxWith bankChart) [CreateDraft (eid 1) (deposit (Just sub1) 300)])
                bank
                (day 2027 12 31)
            )
            `shouldBe` [(Just sub1, 0), (Just sub2, 0)]
