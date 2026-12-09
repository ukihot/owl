-- | コントローラー：取引先の使用停止（FR-MST-004 AC-096）。入力欄を 'DeactivateCounterpartyRequest' に詰め替える。
module Owl.Interface.Controller.Master.DeactivateCounterparty
    ( DeactivateCounterpartyField (..)
    , deactivateCounterpartyFields
    , deactivateCounterpartyRequest
    , deactivateCounterpartyUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Master.DeactivateCounterparty (deactivateCounterparty)
import Owl.Application.Port.Master.DeactivateCounterparty
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data DeactivateCounterpartyField
    = DeactivateCounterpartyCounterparty
    | DeactivateCounterpartyReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
deactivateCounterpartyFields :: Text -> [(DeactivateCounterpartyField, Text)]
deactivateCounterpartyFields counterparty =
    [ (DeactivateCounterpartyCounterparty, counterparty)
    , (DeactivateCounterpartyReason, mempty)
    ]


deactivateCounterpartyRequest
    :: Form DeactivateCounterpartyField
    -> Either [FieldError DeactivateCounterpartyField] DeactivateCounterpartyRequest
deactivateCounterpartyRequest form =
    toEither
        ( DeactivateCounterpartyRequest
            <$> text form DeactivateCounterpartyCounterparty
            <*> text form DeactivateCounterpartyReason
        )


deactivateCounterpartyUseCase
    :: Form DeactivateCounterpartyField
    -> Either [FieldError DeactivateCounterpartyField] (UseCase DeactivateCounterpartyResponse)
deactivateCounterpartyUseCase form = (\r env s -> deactivateCounterparty env s r) <$> deactivateCounterpartyRequest form
