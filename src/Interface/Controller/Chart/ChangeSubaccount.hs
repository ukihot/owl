-- | コントローラー：補助科目の変更（FR-MST-003）。入力欄を 'ChangeSubaccountRequest' に詰め替える。
module Interface.Controller.Chart.ChangeSubaccount
    ( ChangeSubaccountField (..)
    , changeSubaccountFields
    , changeSubaccountRequest
    , changeSubaccountUseCase
    )
where

import Data.Text (Text)

import Application.Command.Chart.ChangeSubaccount (changeSubaccount)
import Application.Port.Chart.ChangeSubaccount
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data ChangeSubaccountField
    = ChangeSubaccountAccount
    | ChangeSubaccountCode
    | ChangeSubaccountNewCode
    | ChangeSubaccountNewName
    | ChangeSubaccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
changeSubaccountFields :: Text -> Text -> Text -> Text -> [(ChangeSubaccountField, Text)]
changeSubaccountFields account code newCode name =
    [ (ChangeSubaccountAccount, account)
    , (ChangeSubaccountCode, code)
    , (ChangeSubaccountNewCode, newCode)
    , (ChangeSubaccountNewName, name)
    , (ChangeSubaccountReason, mempty)
    ]


changeSubaccountRequest
    :: Form ChangeSubaccountField -> Either [FieldError ChangeSubaccountField] ChangeSubaccountRequest
changeSubaccountRequest form =
    toEither
        ( ChangeSubaccountRequest
            <$> text form ChangeSubaccountAccount
            <*> text form ChangeSubaccountCode
            <*> text form ChangeSubaccountNewCode
            <*> text form ChangeSubaccountNewName
            <*> text form ChangeSubaccountReason
        )


changeSubaccountUseCase
    :: Form ChangeSubaccountField
    -> Either [FieldError ChangeSubaccountField] (UseCase ChangeSubaccountResponse)
changeSubaccountUseCase form = (\r env s -> changeSubaccount env s r) <$> changeSubaccountRequest form
