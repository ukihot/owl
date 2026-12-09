-- | コントローラー：科目の移動（FR-ACC-003 FR-MST-002）。入力欄を 'MoveAccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.MoveAccount
    ( MoveAccountField (..)
    , moveAccountFields
    , moveAccountRequest
    , moveAccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.MoveAccount (moveAccount)
import Owl.Application.Port.Chart.MoveAccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data MoveAccountField
    = MoveAccountAccount
    | MoveAccountNewParent
    | MoveAccountReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
moveAccountFields :: Text -> [(MoveAccountField, Text)]
moveAccountFields code =
    [ (MoveAccountAccount, code)
    , (MoveAccountNewParent, mempty)
    , (MoveAccountReason, mempty)
    ]


moveAccountRequest
    :: Form MoveAccountField -> Either [FieldError MoveAccountField] MoveAccountRequest
moveAccountRequest form =
    toEither
        ( MoveAccountRequest
            <$> text form MoveAccountAccount
            <*> text form MoveAccountNewParent
            <*> text form MoveAccountReason
        )


moveAccountUseCase
    :: Form MoveAccountField -> Either [FieldError MoveAccountField] (UseCase MoveAccountResponse)
moveAccountUseCase form = (\r env s -> moveAccount env s r) <$> moveAccountRequest form
