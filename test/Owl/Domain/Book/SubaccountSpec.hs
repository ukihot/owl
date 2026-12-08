-- | 補助科目：勘定科目の集約の子エンティティ（設計書 6.1.3、A8、FR-MST-003）。
module Owl.Domain.Book.SubaccountSpec (spec) where

import Test.Hspec hiding (after)

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account
import Support.Fixtures


sid :: Int -> SubaccountId
sid = mkId


after :: [AccountCommand] -> AccountCommand -> Either [AccountError] AccountEvent
after cmds cmd = decide (const unused) cmd (chartFrom (standardChart <> cmds))


-- | 普通預金に口座の補助科目を一つ足した科目表。
withAccount :: [AccountCommand]
withAccount = [AddSubaccount bank (sid 1) "01" "みずほ銀行"]


subOf :: [AccountCommand] -> Maybe Subaccount
subOf cmds = findSubaccount bank (sid 1) (chartFrom (standardChart <> withAccount <> cmds))


spec :: Spec
spec = do
    describe "AddSubaccount（A8, FR-MST-003）" $ do
        it "A8 勘定科目の下に補助科目を足し、コードと名称を保持する" $ do
            fmap subaccountCode (subOf []) `shouldBe` Just "01"
            fmap subaccountName (subOf []) `shouldBe` Just "みずほ銀行"
            fmap subaccountStatus (subOf []) `shouldBe` Just Active
        it "親の勘定科目から補助科目の一覧を得る" $
            fmap (Map.keys . subaccountsOf) (findAccount bank (chartFrom (standardChart <> withAccount)))
                `shouldBe` Just [sid 1]
        it "A8 同じ勘定科目の中で重複するコードを拒否する" $
            after withAccount (AddSubaccount bank (sid 2) "01" "三井住友銀行")
                `shouldRejectWith` DuplicateSubaccountCode bank "01"
        it "A8 別の勘定科目なら同じコードを受理する" $
            shouldAccept (after withAccount (AddSubaccount payable (sid 2) "01" "山田商事"))
        it "A8 無効化した補助科目のコードも重複とする" $
            after
                (withAccount <> [DeactivateSubaccount bank (sid 1) why])
                (AddSubaccount bank (sid 2) "01" "三井住友銀行")
                `shouldRejectWith` DuplicateSubaccountCode bank "01"
        it "帳簿の中で重複する補助科目 ID を拒否する（別の勘定科目でも）" $
            after withAccount (AddSubaccount payable (sid 1) "01" "山田商事")
                `shouldRejectWith` DuplicateSubaccountId (sid 1)
        it "空のコードと名称をまとめて拒否する" $
            after [] (AddSubaccount bank (sid 1) " " "")
                `shouldBe` Left [EmptySubaccountCode, EmptySubaccountName]
        it "集計科目には補助科目を足せない" $
            after [] (AddSubaccount sgaGroup (sid 1) "01" "x") `shouldRejectWith` SubaccountOnAggregate sgaGroup
        it "無効な勘定科目には補助科目を足せない" $
            after [DeactivateAccount supplies why] (AddSubaccount supplies (sid 1) "01" "x")
                `shouldRejectWith` AccountInactive supplies
        it "未登録の勘定科目を拒否する" $
            after [] (AddSubaccount (aid 777) (sid 1) "01" "x") `shouldRejectWith` AccountNotFound (aid 777)

    describe "ChangeSubaccount（A8, MS3）" $ do
        it "名称とコードを変えても ID は変わらない" $
            fmap subaccountName (subOf [ChangeSubaccount bank (sid 1) "01" "みずほ銀行 本店" why])
                `shouldBe` Just "みずほ銀行 本店"
        it "A8 他の補助科目のコードへの変更を拒否する" $
            after
                (withAccount <> [AddSubaccount bank (sid 2) "02" "三井住友銀行"])
                (ChangeSubaccount bank (sid 2) "01" "三井住友銀行" why)
                `shouldRejectWith` DuplicateSubaccountCode bank "01"
        it "自分のコードのままの変更は受理する" $
            shouldAccept (after withAccount (ChangeSubaccount bank (sid 1) "01" "名称の変更" why))
        it "親の違う補助科目の変更を拒否する（集約ルートを経由する）" $
            after withAccount (ChangeSubaccount payable (sid 1) "01" "x" why)
                `shouldRejectWith` SubaccountNotFound payable (sid 1)

    describe "DeactivateSubaccount / ReactivateSubaccount" $ do
        it "無効化しても削除せず、理由を保持する" $
            fmap subaccountStatus (subOf [DeactivateSubaccount bank (sid 1) why]) `shouldBe` Just (Inactive why)
        it "二重の無効化を拒否する" $
            after
                (withAccount <> [DeactivateSubaccount bank (sid 1) why])
                (DeactivateSubaccount bank (sid 1) why)
                `shouldRejectWith` SubaccountAlreadyInactive (sid 1)
        it "再有効化する" $
            fmap
                subaccountStatus
                (subOf [DeactivateSubaccount bank (sid 1) why, ReactivateSubaccount bank (sid 1) why])
                `shouldBe` Just Active
        it "有効な補助科目の再有効化を拒否する" $
            after withAccount (ReactivateSubaccount bank (sid 1) why)
                `shouldRejectWith` SubaccountAlreadyActive (sid 1)
        it "未登録の補助科目を拒否する" $
            after withAccount (DeactivateSubaccount bank (sid 9) why)
                `shouldRejectWith` SubaccountNotFound bank (sid 9)

    describe "SetSubaccountRequirement（FR-MST-003）" $ do
        it "補助科目の指定を必須にする" $
            fmap
                subaccountRequirement
                ( findAccount
                    bank
                    (chartFrom (standardChart <> withAccount <> [SetSubaccountRequirement bank Required why]))
                )
                `shouldBe` Just Required
        it "既定は任意" $
            fmap subaccountRequirement (findAccount bank stdChart) `shouldBe` Just Optional
        it "有効な補助科目のない勘定科目を必須にできない" $
            after [] (SetSubaccountRequirement bank Required why)
                `shouldRejectWith` RequiredWithoutSubaccounts bank
        it "同じ設定への変更を拒否する" $
            after withAccount (SetSubaccountRequirement bank Optional why)
                `shouldRejectWith` SubaccountRequirementUnchanged bank
        it "必須の勘定科目で最後の有効な補助科目は無効化できない" $
            after
                (withAccount <> [SetSubaccountRequirement bank Required why])
                (DeactivateSubaccount bank (sid 1) why)
                `shouldRejectWith` RequiredWithoutSubaccounts bank
