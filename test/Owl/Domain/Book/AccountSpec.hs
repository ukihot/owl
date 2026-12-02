module Owl.Domain.Book.AccountSpec (spec) where

import Test.Hspec hiding (after)

import Owl.Domain.Book.Account
import Support.Fixtures


run :: AccountCommand -> Either [AccountError] AccountEvent
run cmd = decide (const unused) cmd stdChart


runWith :: AccountUsage -> AccountCommand -> Either [AccountError] AccountEvent
runWith u cmd = decide (const u) cmd stdChart


after :: [AccountCommand] -> AccountCommand -> Either [AccountError] AccountEvent
after cmds cmd = decide (const unused) cmd (chartFrom (standardChart <> cmds))


spec :: Spec
spec = do
    describe "deriveNormalSide（accountType と contra から導出）" $ do
        let
            side a = deriveNormalSide <$> findAccount a stdChart
        it "asset is debit" $ side bank `shouldBe` Just Debit
        it "contra asset is credit" $ side accumDep `shouldBe` Just Credit
        it "liability is credit" $ side payable `shouldBe` Just Credit
        it "contra equity is debit" $ side ownerDraw `shouldBe` Just Debit
        it "income is credit" $ side sales `shouldBe` Just Credit
        it "expense is debit" $ side supplies `shouldBe` Just Debit

    describe "A2 子は親の accountType を継承する" $
        it "leaf under PPE is an asset" $
            accountType <$> findAccount accumDep stdChart `shouldBe` Just Asset

    describe "AddAccount 正常系" $ do
        it "adds a leaf under an aggregate" $
            shouldAccept (run (AddAccount (aid 9001) (leaf "5111" sgaGroup)))
        it "applied account is active and findable by code" $ do
            let
                c = chartFrom (standardChart <> [AddAccount (aid 9001) (leaf "5111" sgaGroup)])
            (status <$> findAccount (aid 9001) c) `shouldBe` Just Active
            (accountId <$> findAccountByCode "5111" c) `shouldBe` Just (aid 9001)

    describe "AddAccount 異常系" $ do
        it "rejects duplicate account id" $
            run (AddAccount bank (leaf "9999" cashGroup)) `shouldRejectWith` DuplicateAccountId bank
        it "A1 rejects duplicate code" $
            run (AddAccount (aid 9001) (leaf "1012" cashGroup)) `shouldRejectWith` DuplicateCode "1012"
        it "A1 rejects duplicate code even of an inactive account" $
            after [DeactivateAccount supplies why] (AddAccount (aid 9001) (leaf "5110" sgaGroup))
                `shouldRejectWith` DuplicateCode "5110"
        it "rejects empty code" $
            run (AddAccount (aid 9001) (leaf "  " sgaGroup)) `shouldRejectWith` EmptyCode
        it "rejects empty name" $
            run (AddAccount (aid 9001) ((leaf "5111" sgaGroup) {naName = " "})) `shouldRejectWith` EmptyName
        it "A2 rejects a second root for the same accountType" $
            run (AddAccount (aid 9001) (root "9" Asset)) `shouldRejectWith` RootExists Asset
        it "A2 rejects a root without accountType" $
            run (AddAccount (aid 9001) ((root "9" Asset) {naAccountType = Nothing}))
                `shouldRejectWith` MissingAccountType
        it "A2 rejects accountType on a non-root (accountType is inherited)" $
            run (AddAccount (aid 9001) ((leaf "5111" sgaGroup) {naAccountType = Just Asset}))
                `shouldRejectWith` AccountTypeOnlyForRoot
        it "A3 rejects a postable root" $
            run (AddAccount (aid 9001) ((root "9" Asset) {naPostable = True}))
                `shouldRejectWith` RootMustBeAggregate
        it "A3 rejects a contra root" $
            run (AddAccount (aid 9001) ((root "9" Asset) {naContra = True}))
                `shouldRejectWith` RootMustBeAggregate
        it "rejects unknown parent" $
            run (AddAccount (aid 9001) (leaf "5111" (aid 777))) `shouldRejectWith` ParentNotFound (aid 777)
        it "A3 rejects a child under a postable account" $
            run (AddAccount (aid 9001) (leaf "5111" supplies)) `shouldRejectWith` ParentIsPostable supplies
        it "rejects a child under an inactive parent" $
            after
                [ DeactivateAccount supplies why
                , AddAccount (aid 8000) (group' "52" expensesRoot)
                , DeactivateAccount (aid 8000) why
                ]
                (AddAccount (aid 9001) (leaf "5201" (aid 8000)))
                `shouldRejectWith` ParentInactive (aid 8000)
        it "rejects open-item flag on an aggregate" $
            run (AddAccount (aid 9001) ((group' "52" expensesRoot) {naOpenItem = True}))
                `shouldRejectWith` FlagRequiresPostable
        it "rejects reconcilable flag on an aggregate" $
            run (AddAccount (aid 9001) ((group' "52" expensesRoot) {naReconcilable = True}))
                `shouldRejectWith` FlagRequiresPostable
        it "3.5 reports every violation at once" $
            run (AddAccount bank ((leaf "1012" (aid 777)) {naName = ""}))
                `shouldBe` Left [DuplicateAccountId bank, DuplicateCode "1012", EmptyName, ParentNotFound (aid 777)]

    describe "RenameAccount（A4：参照は id のまま）" $ do
        it "renames code and name" $ shouldAccept (run (RenameAccount supplies "5120" "事務用品費" why))
        it "keeps the account id after rename" $ do
            let
                c = chartFrom (standardChart <> [RenameAccount supplies "5120" "事務用品費" why])
            (accountId <$> findAccountByCode "5120" c) `shouldBe` Just supplies
            findAccountByCode "5110" c `shouldBe` Nothing
        it "allows keeping its own code" $ shouldAccept (run (RenameAccount supplies "5110" "消耗品" why))
        it "rejects unknown account" $
            run (RenameAccount (aid 777) "x" "x" why) `shouldRejectWith` AccountNotFound (aid 777)
        it "rejects a code used by another account" $
            run (RenameAccount supplies "1012" "x" why) `shouldRejectWith` DuplicateCode "1012"
        it "rejects empty name" $ run (RenameAccount supplies "5110" "" why) `shouldRejectWith` EmptyName
        it "rejects empty code" $ run (RenameAccount supplies "" "x" why) `shouldRejectWith` EmptyCode

    describe "MoveAccount（分類の変更。A2/A3/A5）" $ do
        let
            newGroup = AddAccount (aid 8000) (group' "52" expensesRoot)
        it "moves a leaf to another aggregate of the same accountType" $
            shouldAccept (after [newGroup] (MoveAccount supplies (aid 8000) why))
        it "rejects moving a root" $
            run (MoveAccount assetsRoot expensesRoot why) `shouldRejectWith` CannotMoveRoot
        it "rejects unknown account" $
            run (MoveAccount (aid 777) sgaGroup why) `shouldRejectWith` AccountNotFound (aid 777)
        it "rejects unknown parent" $
            run (MoveAccount supplies (aid 777) why) `shouldRejectWith` ParentNotFound (aid 777)
        it "A5 rejects moving across elements" $
            run (MoveAccount supplies cashGroup why) `shouldRejectWith` AccountTypeMismatch Expense Asset
        it "A3 rejects moving under a postable account" $
            run (MoveAccount supplies sales why) `shouldRejectWith` ParentIsPostable sales
        it "A2 rejects moving under itself" $
            run (MoveAccount cashGroup cashGroup why) `shouldRejectWith` CycleDetected
        it "A2 rejects moving under its own descendant" $
            run (MoveAccount currentAssets cashGroup why) `shouldRejectWith` CycleDetected
        it "rejects a no-op move" $
            run (MoveAccount supplies sgaGroup why) `shouldRejectWith` AlreadyUnderParent
        it "rejects moving under an inactive parent" $
            after [newGroup, DeactivateAccount (aid 8000) why] (MoveAccount supplies (aid 8000) why)
                `shouldRejectWith` ParentInactive (aid 8000)

    describe "DeactivateAccount（A6）" $ do
        it "deactivates an unused leaf" $ shouldAccept (run (DeactivateAccount supplies why))
        it "rejects unknown account" $
            run (DeactivateAccount (aid 777) why) `shouldRejectWith` AccountNotFound (aid 777)
        it "rejects a non-zero balance" $
            runWith unused {balanceIsZero = False} (DeactivateAccount bank why)
                `shouldRejectWith` NonZeroBalance bank
        it "rejects remaining open items" $
            runWith unused {hasOpenItems = True} (DeactivateAccount payable why)
                `shouldRejectWith` OpenItemsRemain payable
        it "rejects an aggregate with active findChildren" $
            run (DeactivateAccount sgaGroup why) `shouldRejectWith` HasActiveChildren sgaGroup
        it "rejects deactivating a root" $
            run (DeactivateAccount assetsRoot why) `shouldRejectWith` CannotDeactivateRoot
        it "rejects deactivating twice" $
            after [DeactivateAccount supplies why] (DeactivateAccount supplies why)
                `shouldRejectWith` AlreadyInactive supplies
        it "allows an aggregate once all findChildren are inactive" $
            shouldAccept (after [DeactivateAccount supplies why] (DeactivateAccount sgaGroup why))

    describe "ReactivateAccount" $ do
        it "reactivates an inactive account" $
            shouldAccept (after [DeactivateAccount supplies why] (ReactivateAccount supplies why))
        it "rejects an active account" $
            run (ReactivateAccount supplies why) `shouldRejectWith` AlreadyActive supplies
        it "rejects when parent is inactive" $
            after
                [DeactivateAccount supplies why, DeactivateAccount sgaGroup why]
                (ReactivateAccount supplies why)
                `shouldRejectWith` ParentInactive sgaGroup

    describe "derivePostability（LedgerState が参照する。J4/A3）" $ do
        it "postable active leaf" $ derivePostability supplies stdChart `shouldBe` Postable
        it "aggregate is not postable" $ derivePostability sgaGroup stdChart `shouldBe` IsAggregate
        it "unknown account" $ derivePostability (aid 777) stdChart `shouldBe` UnknownAccount
        it "inactive leaf" $
            derivePostability supplies (chartFrom (standardChart <> [DeactivateAccount supplies why]))
                `shouldBe` IsInactive
