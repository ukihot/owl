-- | コントローラー：補助科目の使用再開（FR-MST-003 AC-096）。入力欄を 'ReactivateSubaccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.ReactivateSubaccount
    ( ReactivateSubaccountField (..)
    , reactivateSubaccountFields
    , reactivateSubaccountRequest
    , reactivateSubaccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.ReactivateSubaccount (reactivateSubaccount)
import Owl.Application.Port.Chart.ReactivateSubaccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data ReactivateSubaccountField
    = ReactivateSubaccountAccount
    | ReactivateSubaccountCode
    | ReactivateSubaccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
reactivateSubaccountFields :: Text -> Text -> [(ReactivateSubaccountField, Text)]
reactivateSubaccountFields account code =
    [ (ReactivateSubaccountAccount, account)
    , (ReactivateSubaccountCode, code)
    , (ReactivateSubaccountReason, mempty)
    ]


reactivateSubaccountRequest
    :: Form ReactivateSubaccountField
    -> Either [FieldError ReactivateSubaccountField] ReactivateSubaccountRequest
reactivateSubaccountRequest form =
    toEither
        ( ReactivateSubaccountRequest
            <$> text form ReactivateSubaccountAccount
            <*> text form ReactivateSubaccountCode
            <*> text form ReactivateSubaccountReason
        )


reactivateSubaccountUseCase
    :: Form ReactivateSubaccountField
    -> Either [FieldError ReactivateSubaccountField] (UseCase ReactivateSubaccountResponse)
reactivateSubaccountUseCase form = (\r env s -> reactivateSubaccount env s r) <$> reactivateSubaccountRequest form
