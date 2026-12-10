-- | コントローラー：科目の使用停止（FR-ACC-004 AC-096）。入力欄を 'DeactivateAccountRequest' に詰め替える。
module Interface.Controller.Chart.DeactivateAccount
    ( DeactivateAccountField (..)
    , deactivateAccountFields
    , deactivateAccountRequest
    , deactivateAccountUseCase
    )
where

import Data.Text (Text)

import Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Application.Port.Chart.DeactivateAccount
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data DeactivateAccountField
    = DeactivateAccountAccount
    | DeactivateAccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
deactivateAccountFields :: Text -> [(DeactivateAccountField, Text)]
deactivateAccountFields code =
    [ (DeactivateAccountAccount, code)
    , (DeactivateAccountReason, mempty)
    ]


deactivateAccountRequest
    :: Form DeactivateAccountField -> Either [FieldError DeactivateAccountField] DeactivateAccountRequest
deactivateAccountRequest form =
    toEither
        ( DeactivateAccountRequest
            <$> text form DeactivateAccountAccount
            <*> text form DeactivateAccountReason
        )


deactivateAccountUseCase
    :: Form DeactivateAccountField
    -> Either [FieldError DeactivateAccountField] (UseCase DeactivateAccountResponse)
deactivateAccountUseCase form = (\r env s -> deactivateAccount env s r) <$> deactivateAccountRequest form
