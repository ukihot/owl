{- | 入力欄の画面の種類：画面ごとの入力欄の型・題・欄の名前・欄が受けるマスタ（FR-MST-007）と、送信。
帳簿の作成・取引の記録・仕訳の取消と、マスタの編集（FR-MST-008）。
-}
module Interface.Forms
    ( FormKind (..)
    , formTitle
    , formActivity
    , fieldLabel
    , fieldLookup
    , formPreface
    , submit
    , Opening (..)
    , masterForm
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book.Account (SubaccountRequirement (..))
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Book.CreateBook (bookFieldLabel, createBookTitle)
import Interface.Catalog.Book.Recovery
    ( recoveryFieldLabel
    , recoveryMismatchText
    , recoveryPreface
    , recoveryTitle
    )
import Interface.Catalog.Chart.AddAccount (addAccountFieldLabel, addAccountTitle)
import Interface.Catalog.Chart.AddSubaccount (addSubaccountFieldLabel, addSubaccountTitle)
import Interface.Catalog.Chart.ChangeSubaccount
    ( changeSubaccountFieldLabel
    , changeSubaccountTitle
    )
import Interface.Catalog.Chart.DeactivateAccount
    ( deactivateAccountFieldLabel
    , deactivateAccountTitle
    )
import Interface.Catalog.Chart.DeactivateSubaccount
    ( deactivateSubaccountFieldLabel
    , deactivateSubaccountTitle
    )
import Interface.Catalog.Chart.MoveAccount (moveAccountFieldLabel, moveAccountTitle)
import Interface.Catalog.Chart.ReactivateAccount
    ( reactivateAccountFieldLabel
    , reactivateAccountTitle
    )
import Interface.Catalog.Chart.ReactivateSubaccount
    ( reactivateSubaccountFieldLabel
    , reactivateSubaccountTitle
    )
import Interface.Catalog.Chart.RenameAccount (renameAccountFieldLabel, renameAccountTitle)
import Interface.Catalog.Chart.SetSubaccountRequirement
    ( setSubaccountRequirementFieldLabel
    , setSubaccountRequirementTitle
    )
import Interface.Catalog.Journal.ReverseJournal (reversalFieldLabel, reverseJournalTitle)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Master.ApplyJournalTemplate
    ( applyJournalTemplateFieldLabel
    , applyJournalTemplateTitle
    )
import Interface.Catalog.Master.ChangeCounterparty
    ( changeCounterpartyFieldLabel
    , changeCounterpartyTitle
    )
import Interface.Catalog.Master.ChangeJournalTemplate
    ( changeJournalTemplateFieldLabel
    , changeJournalTemplateTitle
    )
import Interface.Catalog.Master.ChangeOffice (changeOfficeFieldLabel, changeOfficeTitle)
import Interface.Catalog.Master.CloseOffice (closeOfficeFieldLabel, closeOfficeTitle)
import Interface.Catalog.Master.DeactivateCounterparty
    ( deactivateCounterpartyFieldLabel
    , deactivateCounterpartyTitle
    )
import Interface.Catalog.Master.DeactivateJournalTemplate
    ( deactivateJournalTemplateFieldLabel
    , deactivateJournalTemplateTitle
    )
import Interface.Catalog.Master.ReactivateCounterparty
    ( reactivateCounterpartyFieldLabel
    , reactivateCounterpartyTitle
    )
import Interface.Catalog.Master.ReactivateJournalTemplate
    ( reactivateJournalTemplateFieldLabel
    , reactivateJournalTemplateTitle
    )
import Interface.Catalog.Master.RegisterCounterparty
    ( registerCounterpartyFieldLabel
    , registerCounterpartyTitle
    )
import Interface.Catalog.Master.RegisterJournalTemplate
    ( registerJournalTemplateFieldLabel
    , registerJournalTemplateTitle
    )
import Interface.Catalog.Master.RegisterOffice (registerOfficeFieldLabel, registerOfficeTitle)
import Interface.Catalog.Master.SetPrimaryOffice
    ( setPrimaryOfficeFieldLabel
    , setPrimaryOfficeTitle
    )
import Interface.Catalog.Transaction.RecordTransaction
    ( recordTransactionTitle
    , transactionFieldLabel
    )
import Interface.Controller.Book.CreateBook (BookField, bookUseCase)
import Interface.Controller.Book.Recovery (RecoveryField, recoveryConfirmed)
import Interface.Controller.Chart.AddAccount
    ( AddAccountField (..)
    , addAccountFields
    , addAccountUseCase
    )
import Interface.Controller.Chart.AddSubaccount
    ( AddSubaccountField (..)
    , addSubaccountFields
    , addSubaccountUseCase
    )
import Interface.Controller.Chart.ChangeSubaccount
    ( ChangeSubaccountField (..)
    , changeSubaccountFields
    , changeSubaccountUseCase
    )
import Interface.Controller.Chart.DeactivateAccount
    ( DeactivateAccountField (..)
    , deactivateAccountFields
    , deactivateAccountUseCase
    )
import Interface.Controller.Chart.DeactivateSubaccount
    ( DeactivateSubaccountField (..)
    , deactivateSubaccountFields
    , deactivateSubaccountUseCase
    )
import Interface.Controller.Chart.MoveAccount
    ( MoveAccountField (..)
    , moveAccountFields
    , moveAccountUseCase
    )
import Interface.Controller.Chart.ReactivateAccount
    ( ReactivateAccountField (..)
    , reactivateAccountFields
    , reactivateAccountUseCase
    )
import Interface.Controller.Chart.ReactivateSubaccount
    ( ReactivateSubaccountField (..)
    , reactivateSubaccountFields
    , reactivateSubaccountUseCase
    )
import Interface.Controller.Chart.RenameAccount
    ( RenameAccountField (..)
    , renameAccountFields
    , renameAccountUseCase
    )
import Interface.Controller.Chart.SetSubaccountRequirement
    ( SetSubaccountRequirementField (..)
    , setSubaccountRequirementFields
    , setSubaccountRequirementUseCase
    )
import Interface.Controller.Form (FieldError, Form, UseCase)
import Interface.Controller.Journal.ReverseJournal (ReversalField, reversalUseCase)
import Interface.Controller.Master.ApplyJournalTemplate
    ( ApplyJournalTemplateField (..)
    , applyJournalTemplateFields
    , applyJournalTemplateUseCase
    )
import Interface.Controller.Master.ChangeCounterparty
    ( ChangeCounterpartyField (..)
    , changeCounterpartyFields
    , changeCounterpartyUseCase
    )
import Interface.Controller.Master.ChangeJournalTemplate
    ( ChangeJournalTemplateField (..)
    , changeJournalTemplateFields
    , changeJournalTemplateUseCase
    )
import Interface.Controller.Master.ChangeOffice
    ( ChangeOfficeField (..)
    , changeOfficeFields
    , changeOfficeUseCase
    )
import Interface.Controller.Master.CloseOffice
    ( CloseOfficeField (..)
    , closeOfficeFields
    , closeOfficeUseCase
    )
import Interface.Controller.Master.DeactivateCounterparty
    ( DeactivateCounterpartyField (..)
    , deactivateCounterpartyFields
    , deactivateCounterpartyUseCase
    )
import Interface.Controller.Master.DeactivateJournalTemplate
    ( DeactivateJournalTemplateField (..)
    , deactivateJournalTemplateFields
    , deactivateJournalTemplateUseCase
    )
import Interface.Controller.Master.JournalTemplateForm (formatSearchTerms)
import Interface.Controller.Master.Lookup (Lookup (..))
import Interface.Controller.Master.MasterList (MasterKey (..), MasterTab (..))
import Interface.Controller.Master.ReactivateCounterparty
    ( ReactivateCounterpartyField (..)
    , reactivateCounterpartyFields
    , reactivateCounterpartyUseCase
    )
import Interface.Controller.Master.ReactivateJournalTemplate
    ( ReactivateJournalTemplateField (..)
    , reactivateJournalTemplateFields
    , reactivateJournalTemplateUseCase
    )
import Interface.Controller.Master.RegisterCounterparty
    ( RegisterCounterpartyField (..)
    , registerCounterpartyFields
    , registerCounterpartyUseCase
    )
import Interface.Controller.Master.RegisterJournalTemplate
    ( RegisterJournalTemplateField (..)
    , registerJournalTemplateFields
    , registerJournalTemplateUseCase
    )
import Interface.Controller.Master.RegisterOffice
    ( RegisterOfficeField (..)
    , registerOfficeFields
    , registerOfficeUseCase
    )
import Interface.Controller.Master.SetPrimaryOffice
    ( SetPrimaryOfficeField (..)
    , setPrimaryOfficeFields
    , setPrimaryOfficeUseCase
    )
import Interface.Controller.Transaction.RecordTransaction
    ( TransactionField (..)
    , transactionUseCase
    )
import Interface.Presenter.Book.CreateBook (presentCreatedBook)
import Interface.Presenter.Chart.AddAccount (presentAddAccount)
import Interface.Presenter.Chart.AddSubaccount (presentAddSubaccount)
import Interface.Presenter.Chart.ChangeSubaccount (presentChangeSubaccount)
import Interface.Presenter.Chart.DeactivateAccount (presentDeactivateAccount)
import Interface.Presenter.Chart.DeactivateSubaccount (presentDeactivateSubaccount)
import Interface.Presenter.Chart.MoveAccount (presentMoveAccount)
import Interface.Presenter.Chart.ReactivateAccount (presentReactivateAccount)
import Interface.Presenter.Chart.ReactivateSubaccount (presentReactivateSubaccount)
import Interface.Presenter.Chart.RenameAccount (presentRenameAccount)
import Interface.Presenter.Chart.SetSubaccountRequirement (presentSetSubaccountRequirement)
import Interface.Presenter.Failure (labelsFor, presentFailure, presentFieldErrors)
import Interface.Presenter.Journal.ReverseJournal (presentReversed)
import Interface.Presenter.Master.ApplyJournalTemplate (presentApplyJournalTemplate)
import Interface.Presenter.Master.ChangeCounterparty (presentChangeCounterparty)
import Interface.Presenter.Master.ChangeJournalTemplate (presentChangeJournalTemplate)
import Interface.Presenter.Master.ChangeOffice (presentChangeOffice)
import Interface.Presenter.Master.CloseOffice (presentCloseOffice)
import Interface.Presenter.Master.DeactivateCounterparty (presentDeactivateCounterparty)
import Interface.Presenter.Master.DeactivateJournalTemplate (presentDeactivateJournalTemplate)
import Interface.Presenter.Master.MasterList (MasterItem (..))
import Interface.Presenter.Master.ReactivateCounterparty (presentReactivateCounterparty)
import Interface.Presenter.Master.ReactivateJournalTemplate (presentReactivateJournalTemplate)
import Interface.Presenter.Master.RegisterCounterparty (presentRegisterCounterparty)
import Interface.Presenter.Master.RegisterJournalTemplate (presentRegisterJournalTemplate)
import Interface.Presenter.Master.RegisterOffice (presentRegisterOffice)
import Interface.Presenter.Master.SetPrimaryOffice (presentSetPrimaryOffice)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Transaction.RecordTransaction (presentRecorded)
import Query.MasterView
    ( ChartRow (..)
    , ChartRowKind (..)
    , CounterpartyRow (..)
    , JournalTemplateRow (..)
    , OfficeRow (..)
    )


-- | 入力の画面の種類。入力欄の型 @f@ を画面ごとに決める。
data FormKind f where
    BookForm :: FormKind BookField
    -- | 鍵のない帳簿のフォルダで帳簿の作成を送ったとき：示した復旧コードと、確かめた後に送る帳簿の作成の入力
    RecoveryForm :: RecoveryCode -> Form BookField -> FormKind RecoveryField
    TransactionForm :: FormKind TransactionField
    ReversalForm :: FormKind ReversalField
    RegisterOfficeForm :: FormKind RegisterOfficeField
    ChangeOfficeForm :: FormKind ChangeOfficeField
    SetPrimaryOfficeForm :: FormKind SetPrimaryOfficeField
    CloseOfficeForm :: FormKind CloseOfficeField
    RegisterCounterpartyForm :: FormKind RegisterCounterpartyField
    ChangeCounterpartyForm :: FormKind ChangeCounterpartyField
    DeactivateCounterpartyForm :: FormKind DeactivateCounterpartyField
    ReactivateCounterpartyForm :: FormKind ReactivateCounterpartyField
    AddAccountForm :: FormKind AddAccountField
    RenameAccountForm :: FormKind RenameAccountField
    MoveAccountForm :: FormKind MoveAccountField
    DeactivateAccountForm :: FormKind DeactivateAccountField
    ReactivateAccountForm :: FormKind ReactivateAccountField
    SetSubaccountRequirementForm :: FormKind SetSubaccountRequirementField
    AddSubaccountForm :: FormKind AddSubaccountField
    ChangeSubaccountForm :: FormKind ChangeSubaccountField
    DeactivateSubaccountForm :: FormKind DeactivateSubaccountField
    ReactivateSubaccountForm :: FormKind ReactivateSubaccountField
    RegisterJournalTemplateForm :: FormKind RegisterJournalTemplateField
    ChangeJournalTemplateForm :: FormKind ChangeJournalTemplateField
    DeactivateJournalTemplateForm :: FormKind DeactivateJournalTemplateField
    ReactivateJournalTemplateForm :: FormKind ReactivateJournalTemplateField
    ApplyJournalTemplateForm :: FormKind ApplyJournalTemplateField


deriving stock instance Eq (FormKind f)


deriving stock instance Show (FormKind f)


formTitle :: Language -> FormKind f -> Text
formTitle lang = \case
    BookForm -> createBookTitle lang
    RecoveryForm _ _ -> recoveryTitle lang
    TransactionForm -> recordTransactionTitle lang
    ReversalForm -> reverseJournalTitle lang
    RegisterOfficeForm -> registerOfficeTitle lang
    ChangeOfficeForm -> changeOfficeTitle lang
    SetPrimaryOfficeForm -> setPrimaryOfficeTitle lang
    CloseOfficeForm -> closeOfficeTitle lang
    RegisterCounterpartyForm -> registerCounterpartyTitle lang
    ChangeCounterpartyForm -> changeCounterpartyTitle lang
    DeactivateCounterpartyForm -> deactivateCounterpartyTitle lang
    ReactivateCounterpartyForm -> reactivateCounterpartyTitle lang
    AddAccountForm -> addAccountTitle lang
    RenameAccountForm -> renameAccountTitle lang
    MoveAccountForm -> moveAccountTitle lang
    DeactivateAccountForm -> deactivateAccountTitle lang
    ReactivateAccountForm -> reactivateAccountTitle lang
    SetSubaccountRequirementForm -> setSubaccountRequirementTitle lang
    AddSubaccountForm -> addSubaccountTitle lang
    ChangeSubaccountForm -> changeSubaccountTitle lang
    DeactivateSubaccountForm -> deactivateSubaccountTitle lang
    ReactivateSubaccountForm -> reactivateSubaccountTitle lang
    ApplyJournalTemplateForm -> applyJournalTemplateTitle lang
    ReactivateJournalTemplateForm -> reactivateJournalTemplateTitle lang
    DeactivateJournalTemplateForm -> deactivateJournalTemplateTitle lang
    ChangeJournalTemplateForm -> changeJournalTemplateTitle lang
    RegisterJournalTemplateForm -> registerJournalTemplateTitle lang


-- | 入力欄の上に示す文（復旧コードの確認だけ）。
formPreface :: Language -> FormKind f -> [Text]
formPreface lang = \case
    RecoveryForm code _ -> recoveryPreface lang (recoveryWords code)
    _ -> []


-- | 送ってから結果が出るまでの処理。
formActivity :: FormKind f -> Activity
formActivity = \case
    BookForm -> CreatingBook
    RecoveryForm _ _ -> CreatingBook
    TransactionForm -> RecordingTransaction
    ReversalForm -> ReversingJournal
    RegisterOfficeForm -> SavingMaster
    ChangeOfficeForm -> SavingMaster
    SetPrimaryOfficeForm -> SavingMaster
    CloseOfficeForm -> SavingMaster
    RegisterCounterpartyForm -> SavingMaster
    ChangeCounterpartyForm -> SavingMaster
    DeactivateCounterpartyForm -> SavingMaster
    ReactivateCounterpartyForm -> SavingMaster
    AddAccountForm -> SavingMaster
    RenameAccountForm -> SavingMaster
    MoveAccountForm -> SavingMaster
    DeactivateAccountForm -> SavingMaster
    ReactivateAccountForm -> SavingMaster
    SetSubaccountRequirementForm -> SavingMaster
    AddSubaccountForm -> SavingMaster
    ChangeSubaccountForm -> SavingMaster
    DeactivateSubaccountForm -> SavingMaster
    ReactivateSubaccountForm -> SavingMaster
    ApplyJournalTemplateForm -> SavingMaster
    ReactivateJournalTemplateForm -> SavingMaster
    DeactivateJournalTemplateForm -> SavingMaster
    ChangeJournalTemplateForm -> SavingMaster
    RegisterJournalTemplateForm -> SavingMaster


fieldLabel :: Language -> FormKind f -> f -> Text
fieldLabel lang = \case
    BookForm -> bookFieldLabel lang
    RecoveryForm _ _ -> recoveryFieldLabel lang
    TransactionForm -> transactionFieldLabel lang
    ReversalForm -> reversalFieldLabel lang
    RegisterOfficeForm -> registerOfficeFieldLabel lang
    ChangeOfficeForm -> changeOfficeFieldLabel lang
    SetPrimaryOfficeForm -> setPrimaryOfficeFieldLabel lang
    CloseOfficeForm -> closeOfficeFieldLabel lang
    RegisterCounterpartyForm -> registerCounterpartyFieldLabel lang
    ChangeCounterpartyForm -> changeCounterpartyFieldLabel lang
    DeactivateCounterpartyForm -> deactivateCounterpartyFieldLabel lang
    ReactivateCounterpartyForm -> reactivateCounterpartyFieldLabel lang
    AddAccountForm -> addAccountFieldLabel lang
    RenameAccountForm -> renameAccountFieldLabel lang
    MoveAccountForm -> moveAccountFieldLabel lang
    DeactivateAccountForm -> deactivateAccountFieldLabel lang
    ReactivateAccountForm -> reactivateAccountFieldLabel lang
    SetSubaccountRequirementForm -> setSubaccountRequirementFieldLabel lang
    AddSubaccountForm -> addSubaccountFieldLabel lang
    ChangeSubaccountForm -> changeSubaccountFieldLabel lang
    DeactivateSubaccountForm -> deactivateSubaccountFieldLabel lang
    ReactivateSubaccountForm -> reactivateSubaccountFieldLabel lang
    ApplyJournalTemplateForm -> applyJournalTemplateFieldLabel lang
    ReactivateJournalTemplateForm -> reactivateJournalTemplateFieldLabel lang
    DeactivateJournalTemplateForm -> deactivateJournalTemplateFieldLabel lang
    ChangeJournalTemplateForm -> changeJournalTemplateFieldLabel lang
    RegisterJournalTemplateForm -> registerJournalTemplateFieldLabel lang


-- | 欄が受けるマスタ。候補と @Ctrl+Space@ のマスタの参照はこの欄でだけ使える（FR-MST-007）。
fieldLookup :: FormKind f -> f -> Maybe Lookup
fieldLookup kind field = case (kind, field) of
    (TransactionForm, DebitField) -> Just PostableAccounts
    (TransactionForm, CreditField) -> Just PostableAccounts
    (TransactionForm, CounterpartyField) -> Just Counterparties
    (CloseOfficeForm, CloseOfficeSuccessor) -> Just Offices
    (AddAccountForm, AddAccountParent) -> Just SummaryAccounts
    (MoveAccountForm, MoveAccountNewParent) -> Just SummaryAccounts
    (AddSubaccountForm, AddSubaccountAccount) -> Just PostableAccounts
    _ -> Nothing


{- | 入力欄を送る：コントローラーで詰め替え、ユースケースを実行して保存し、結果をプレゼンターで示す。
失敗したら帳簿は変わらず、セッションも返さない。
-}
submit :: forall f. Language -> OpenBook -> FormKind f -> Form f -> IO (Maybe OpenBook, Notice)
submit lang openedBook kind form = case kind of
    BookForm -> run (presentCreatedBook lang) (bookUseCase form)
    RecoveryForm code book
        | not (recoveryConfirmed code form) -> pure (Nothing, Notice Failed [recoveryMismatchText lang])
        | otherwise ->
            prepareBook openedBook code >>= \case
                Left e -> pure (Nothing, presentFailure lang (labelsFor (openedState openedBook)) (NotSaved e))
                Right prepared -> submit lang prepared BookForm book
    TransactionForm -> run (presentRecorded lang) (transactionUseCase form)
    ReversalForm -> run (presentReversed lang) (reversalUseCase form)
    RegisterOfficeForm -> run (presentRegisterOffice lang) (registerOfficeUseCase form)
    ChangeOfficeForm -> run (presentChangeOffice lang) (changeOfficeUseCase form)
    SetPrimaryOfficeForm -> run (presentSetPrimaryOffice lang) (setPrimaryOfficeUseCase form)
    CloseOfficeForm -> run (presentCloseOffice lang) (closeOfficeUseCase form)
    RegisterCounterpartyForm -> run (presentRegisterCounterparty lang) (registerCounterpartyUseCase form)
    ChangeCounterpartyForm -> run (presentChangeCounterparty lang) (changeCounterpartyUseCase form)
    DeactivateCounterpartyForm -> run (presentDeactivateCounterparty lang) (deactivateCounterpartyUseCase form)
    ReactivateCounterpartyForm -> run (presentReactivateCounterparty lang) (reactivateCounterpartyUseCase form)
    AddAccountForm -> run (presentAddAccount lang) (addAccountUseCase form)
    RenameAccountForm -> run (presentRenameAccount lang) (renameAccountUseCase form)
    MoveAccountForm -> run (presentMoveAccount lang) (moveAccountUseCase form)
    DeactivateAccountForm -> run (presentDeactivateAccount lang) (deactivateAccountUseCase form)
    ReactivateAccountForm -> run (presentReactivateAccount lang) (reactivateAccountUseCase form)
    SetSubaccountRequirementForm -> run (presentSetSubaccountRequirement lang) (setSubaccountRequirementUseCase form)
    AddSubaccountForm -> run (presentAddSubaccount lang) (addSubaccountUseCase form)
    ChangeSubaccountForm -> run (presentChangeSubaccount lang) (changeSubaccountUseCase form)
    DeactivateSubaccountForm -> run (presentDeactivateSubaccount lang) (deactivateSubaccountUseCase form)
    ReactivateSubaccountForm -> run (presentReactivateSubaccount lang) (reactivateSubaccountUseCase form)
    ApplyJournalTemplateForm -> run (presentApplyJournalTemplate lang) (applyJournalTemplateUseCase form)
    ReactivateJournalTemplateForm -> run (presentReactivateJournalTemplate lang) (reactivateJournalTemplateUseCase form)
    DeactivateJournalTemplateForm -> run (presentDeactivateJournalTemplate lang) (deactivateJournalTemplateUseCase form)
    ChangeJournalTemplateForm -> run (presentChangeJournalTemplate lang) (changeJournalTemplateUseCase form)
    RegisterJournalTemplateForm -> run (presentRegisterJournalTemplate lang) (registerJournalTemplateUseCase form)
    where
        run :: (r -> Notice) -> Either [FieldError f] (UseCase r) -> IO (Maybe OpenBook, Notice)
        run present = \case
            Left errors -> pure (Nothing, presentFieldErrors lang (fieldLabel lang kind) errors)
            Right useCase ->
                either
                    (\e -> (Nothing, presentFailure lang (labelsFor (openedState openedBook)) e))
                    (\(next, r) -> (Just next, present r))
                    <$> runUseCase openedBook useCase


-- | 開く入力欄の画面と、欄の初期値。
data Opening where
    Opening :: Ord f => FormKind f -> [(f, Text)] -> Opening


{- | マスタ画面の操作で開く入力欄（FR-MST-008）。編集の操作は選んだ行の項目に対して行い、
項目がない（見出しの行・空の一覧）か、その項目に使えない操作なら 'Nothing'。
使用の停止と再開は、項目の今の状態で切り替える。拠点は閉鎖する（使用の再開はない）。
-}
masterForm :: Day -> MasterTab -> Maybe MasterItem -> MasterKey -> Maybe Opening
masterForm today tab item key = case (key, item) of
    (AddItem, _) -> case tab of
        OfficesTab -> Just (Opening RegisterOfficeForm (registerOfficeFields today))
        AccountsTab -> Just (Opening AddAccountForm (addAccountFields parent))
        CounterpartiesTab -> Just (Opening RegisterCounterpartyForm registerCounterpartyFields)
        TemplatesTab -> Just (Opening RegisterJournalTemplateForm registerJournalTemplateFields)
    (EditItem, Just (OfficeItem ref o)) ->
        Just
            ( Opening
                ChangeOfficeForm
                (changeOfficeFields ref (officeRowName o) (officeRowPostal o) (officeRowAddress o) (officeOpenedOn o))
            )
    (MakePrimary, Just (OfficeItem ref _)) -> Just (Opening SetPrimaryOfficeForm (setPrimaryOfficeFields ref))
    (ToggleItem, Just (OfficeItem ref _)) -> Just (Opening CloseOfficeForm (closeOfficeFields ref today))
    (EditItem, Just (AccountItem r)) -> Just case chartOwner r of
        Nothing -> Opening RenameAccountForm (renameAccountFields (chartCode r) (chartCode r) (chartName r))
        Just owner ->
            Opening
                ChangeSubaccountForm
                (changeSubaccountFields owner (chartCode r) (chartCode r) (chartName r))
    (ToggleItem, Just (AccountItem r)) -> Just case (chartOwner r, chartActive r) of
        (Nothing, True) -> Opening DeactivateAccountForm (deactivateAccountFields (chartCode r))
        (Nothing, False) -> Opening ReactivateAccountForm (reactivateAccountFields (chartCode r))
        (Just owner, True) -> Opening DeactivateSubaccountForm (deactivateSubaccountFields owner (chartCode r))
        (Just owner, False) -> Opening ReactivateSubaccountForm (reactivateSubaccountFields owner (chartCode r))
    (MoveItem, Just (AccountItem r))
        | chartKind r /= SubaccountRow -> Just (Opening MoveAccountForm (moveAccountFields (chartCode r)))
    (AddSubItem, Just (AccountItem r)) -> case (chartOwner r, chartKind r) of
        (Just owner, _) -> Just (Opening AddSubaccountForm (addSubaccountFields owner))
        (Nothing, PostableAccount _) -> Just (Opening AddSubaccountForm (addSubaccountFields (chartCode r)))
        _ -> Nothing
    (RequirementItem, Just (AccountItem r))
        | PostableAccount requirement <- chartKind r ->
            Just
                ( Opening
                    SetSubaccountRequirementForm
                    (setSubaccountRequirementFields (chartCode r) (requirement == Required))
                )
    (EditItem, Just (CounterpartyItem ref c)) ->
        Just
            ( Opening
                ChangeCounterpartyForm
                ( changeCounterpartyFields
                    ref
                    (counterpartyRowName c)
                    (counterpartyRowKana c)
                    (counterpartyRowRegistration c)
                    (counterpartyRowRoles c)
                )
            )
    (ToggleItem, Just (CounterpartyItem ref c))
        | counterpartyRowActive c ->
            Just (Opening DeactivateCounterpartyForm (deactivateCounterpartyFields ref))
        | otherwise -> Just (Opening ReactivateCounterpartyForm (reactivateCounterpartyFields ref))
    (EditItem, Just (TemplateItem ref t lines')) ->
        Just
            ( Opening
                ChangeJournalTemplateForm
                ( changeJournalTemplateFields
                    ref
                    (journalTemplateRowName t)
                    (formatSearchTerms (journalTemplateRowSearchTerms t))
                    (journalTemplateRowDescription t)
                    lines'
                )
            )
    (ToggleItem, Just (TemplateItem ref t _))
        | journalTemplateRowActive t ->
            Just (Opening DeactivateJournalTemplateForm (deactivateJournalTemplateFields ref))
        | otherwise ->
            Just (Opening ReactivateJournalTemplateForm (reactivateJournalTemplateFields ref))
    (ApplyItem, Just (TemplateItem ref t _)) ->
        Just
            ( Opening
                ApplyJournalTemplateForm
                (applyJournalTemplateFields ref today (journalTemplateRowDescription t))
            )
    _ -> Nothing
    where
        -- 集計用の科目を選んでいれば、その下に足す
        parent = case item of
            Just (AccountItem r) | chartKind r == SummaryAccount -> chartCode r
            _ -> mempty
