-- | マスタ画面の操作で開く入力欄（FR-MST-008）と、欄が受けるマスタ（FR-MST-007）。
module Interface.FormsSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Interface.Catalog.Language (Language (..))
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))
import Interface.Forms
import Interface.Presenter.Master.MasterList
    ( MasterItem (..)
    , MasterRow (..)
    , MasterScreen (..)
    , presentMaster
    )
import Query.MasterView (ChartRow (..), ChartRowKind (..))
import Support.AppFixtures (bookCreated)


today :: Day
today = fromGregorian 2027 3 1


-- | 開く入力欄の種類と、欄の初期値。
opened :: Maybe Opening -> Maybe (String, [Text])
opened = fmap \(Opening kind fields) -> (show kind, map snd fields)


-- | 科目のタブで、コードが @c@ の行の項目。
accountItem :: Text -> IO (Maybe MasterItem)
accountItem c = do
    s <- bookCreated
    pure case [ item
              | ItemRow item@(AccountItem r) _ <- masterRows (presentMaster English AccountsTab s)
              , chartCode r == c
              ] of
        item : _ -> Just item
        [] -> Nothing


spec :: Spec
spec = do
    describe "FR-MST-008 AC-099 マスタ画面の操作で開く入力欄" $ do
        it "adds an account under the summary account chosen" $ do
            item <- accountItem "51"
            fmap fst (opened (masterForm today AccountsTab item AddItem)) `shouldBe` Just "AddAccountForm"
            fmap (take 3 . snd) (opened (masterForm today AccountsTab item AddItem))
                `shouldBe` Just ["", "", "51"]
        it "changes the chosen account with its code and name filled in" $ do
            item <- accountItem "5110"
            opened (masterForm today AccountsTab item EditItem)
                `shouldBe` Just ("RenameAccountForm", ["5110", "5110", "消耗品費", ""])
        it "stops using an account in use, and resumes one that is not" $ do
            item <- accountItem "5110"
            fmap fst (opened (masterForm today AccountsTab item ToggleItem))
                `shouldBe` Just "DeactivateAccountForm"
            let
                stopped = case item of
                    Just (AccountItem r) -> Just (AccountItem r {chartActive = False})
                    other -> other
            fmap fst (opened (masterForm today AccountsTab stopped ToggleItem))
                `shouldBe` Just "ReactivateAccountForm"
        it "adds sub-accounts and sets the requirement on postable accounts only" $ do
            postable <- accountItem "1012"
            summary <- accountItem "10"
            fmap fst (opened (masterForm today AccountsTab postable AddSubItem))
                `shouldBe` Just "AddSubaccountForm"
            fmap fst (opened (masterForm today AccountsTab postable RequirementItem))
                `shouldBe` Just "SetSubaccountRequirementForm"
            fmap fst (opened (masterForm today AccountsTab summary AddSubItem)) `shouldBe` Nothing
            fmap fst (opened (masterForm today AccountsTab summary RequirementItem)) `shouldBe` Nothing
        it "edits a sub-account (not its account) when a sub-account row is chosen" $ do
            item <- accountItem "1012"
            let
                sub = case item of
                    Just (AccountItem r) ->
                        Just
                            ( AccountItem
                                r {chartCode = "01", chartName = "みどり銀行", chartKind = SubaccountRow, chartOwner = Just "1012"}
                            )
                    other -> other
            fmap fst (opened (masterForm today AccountsTab sub EditItem)) `shouldBe` Just "ChangeSubaccountForm"
            fmap fst (opened (masterForm today AccountsTab sub ToggleItem))
                `shouldBe` Just "DeactivateSubaccountForm"
            fmap fst (opened (masterForm today AccountsTab sub MoveItem)) `shouldBe` Nothing
        it "closes the chosen office and makes another the primary one" $ do
            s <- bookCreated
            let
                item = case masterRows (presentMaster English OfficesTab s) of
                    ItemRow i _ : _ -> Just i
                    _ -> Nothing
            fmap fst (opened (masterForm today OfficesTab item ToggleItem)) `shouldBe` Just "CloseOfficeForm"
            fmap fst (opened (masterForm today OfficesTab item MakePrimary))
                `shouldBe` Just "SetPrimaryOfficeForm"
        it "does nothing on a heading row or with nothing chosen, except adding" $ do
            opened (masterForm today AccountsTab Nothing EditItem) `shouldBe` Nothing
            fmap fst (opened (masterForm today CounterpartiesTab Nothing AddItem))
                `shouldBe` Just "RegisterCounterpartyForm"
            fmap fst (opened (masterForm today TemplatesTab Nothing AddItem))
                `shouldBe` Just "RegisterJournalTemplateForm"
            opened (masterForm today TemplatesTab Nothing ApplyItem) `shouldBe` Nothing

    describe "FR-MST-007 欄が受けるマスタ" $
        it "offers accounts on the debit and credit fields and counterparties on the counterparty field" $ do
            map (fieldLookup TransactionForm) [DebitField, CreditField, CounterpartyField, DescriptionField]
                `shouldBe` [Just PostableAccounts, Just PostableAccounts, Just Counterparties, Nothing]
