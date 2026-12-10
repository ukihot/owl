-- | コントローラー：補助科目の使用再開（FR-MST-003 AC-096）。入力欄を 'ReactivateSubaccountRequest' に詰め替える。
module Interface.Controller.Chart.ReactivateSubaccount
    ( ReactivateSubaccountField (..)
    , reactivateSubaccountFields
    , reactivateSubaccountRequest
    , reactivateSubaccountUseCase
    )
where

import Data.Text (Text)

import Application.Command.Chart.ReactivateSubaccount (reactivateSubaccount)
import Application.Port.Chart.ReactivateSubaccount
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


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
