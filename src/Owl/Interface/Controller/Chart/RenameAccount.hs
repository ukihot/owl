-- | コントローラー：科目の変更（FR-ACC-003 FR-MST-002）。入力欄を 'RenameAccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.RenameAccount
    ( RenameAccountField (..)
    , renameAccountFields
    , renameAccountRequest
    , renameAccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.RenameAccount (renameAccount)
import Owl.Application.Port.Chart.RenameAccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data RenameAccountField
    = RenameAccountAccount
    | RenameAccountNewCode
    | RenameAccountNewName
    | RenameAccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
renameAccountFields :: Text -> Text -> Text -> [(RenameAccountField, Text)]
renameAccountFields code newCode name =
    [ (RenameAccountAccount, code)
    , (RenameAccountNewCode, newCode)
    , (RenameAccountNewName, name)
    , (RenameAccountReason, mempty)
    ]


renameAccountRequest
    :: Form RenameAccountField -> Either [FieldError RenameAccountField] RenameAccountRequest
renameAccountRequest form =
    toEither
        ( RenameAccountRequest
            <$> text form RenameAccountAccount
            <*> text form RenameAccountNewCode
            <*> text form RenameAccountNewName
            <*> text form RenameAccountReason
        )


renameAccountUseCase
    :: Form RenameAccountField -> Either [FieldError RenameAccountField] (UseCase RenameAccountResponse)
renameAccountUseCase form = (\r env s -> renameAccount env s r) <$> renameAccountRequest form
