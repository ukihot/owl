-- | コントローラー：補助科目の使用停止（FR-MST-003 AC-096）。入力欄を 'DeactivateSubaccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.DeactivateSubaccount
    ( DeactivateSubaccountField (..)
    , deactivateSubaccountFields
    , deactivateSubaccountRequest
    , deactivateSubaccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.DeactivateSubaccount (deactivateSubaccount)
import Owl.Application.Port.Chart.DeactivateSubaccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data DeactivateSubaccountField
    = DeactivateSubaccountAccount
    | DeactivateSubaccountCode
    | DeactivateSubaccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
deactivateSubaccountFields :: Text -> Text -> [(DeactivateSubaccountField, Text)]
deactivateSubaccountFields account code =
    [ (DeactivateSubaccountAccount, account)
    , (DeactivateSubaccountCode, code)
    , (DeactivateSubaccountReason, mempty)
    ]


deactivateSubaccountRequest
    :: Form DeactivateSubaccountField
    -> Either [FieldError DeactivateSubaccountField] DeactivateSubaccountRequest
deactivateSubaccountRequest form =
    toEither
        ( DeactivateSubaccountRequest
            <$> text form DeactivateSubaccountAccount
            <*> text form DeactivateSubaccountCode
            <*> text form DeactivateSubaccountReason
        )


deactivateSubaccountUseCase
    :: Form DeactivateSubaccountField
    -> Either [FieldError DeactivateSubaccountField] (UseCase DeactivateSubaccountResponse)
deactivateSubaccountUseCase form = (\r env s -> deactivateSubaccount env s r) <$> deactivateSubaccountRequest form
