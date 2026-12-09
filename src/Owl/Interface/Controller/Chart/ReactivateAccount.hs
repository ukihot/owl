-- | コントローラー：科目の使用再開（FR-ACC-004 AC-096）。入力欄を 'ReactivateAccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.ReactivateAccount
    ( ReactivateAccountField (..)
    , reactivateAccountFields
    , reactivateAccountRequest
    , reactivateAccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.ReactivateAccount (reactivateAccount)
import Owl.Application.Port.Chart.ReactivateAccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data ReactivateAccountField
    = ReactivateAccountAccount
    | ReactivateAccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
reactivateAccountFields :: Text -> [(ReactivateAccountField, Text)]
reactivateAccountFields code =
    [ (ReactivateAccountAccount, code)
    , (ReactivateAccountReason, mempty)
    ]


reactivateAccountRequest
    :: Form ReactivateAccountField -> Either [FieldError ReactivateAccountField] ReactivateAccountRequest
reactivateAccountRequest form =
    toEither
        ( ReactivateAccountRequest
            <$> text form ReactivateAccountAccount
            <*> text form ReactivateAccountReason
        )


reactivateAccountUseCase
    :: Form ReactivateAccountField
    -> Either [FieldError ReactivateAccountField] (UseCase ReactivateAccountResponse)
reactivateAccountUseCase form = (\r env s -> reactivateAccount env s r) <$> reactivateAccountRequest form
