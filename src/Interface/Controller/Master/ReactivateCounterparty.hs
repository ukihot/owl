-- | コントローラー：取引先の使用再開（FR-MST-004 AC-096）。入力欄を 'ReactivateCounterpartyRequest' に詰め替える。
module Interface.Controller.Master.ReactivateCounterparty
    ( ReactivateCounterpartyField (..)
    , reactivateCounterpartyFields
    , reactivateCounterpartyRequest
    , reactivateCounterpartyUseCase
    )
where

import Data.Text (Text)

import Application.Command.Master.ReactivateCounterparty (reactivateCounterparty)
import Application.Port.Master.ReactivateCounterparty
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data ReactivateCounterpartyField
    = ReactivateCounterpartyCounterparty
    | ReactivateCounterpartyReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
reactivateCounterpartyFields :: Text -> [(ReactivateCounterpartyField, Text)]
reactivateCounterpartyFields counterparty =
    [ (ReactivateCounterpartyCounterparty, counterparty)
    , (ReactivateCounterpartyReason, mempty)
    ]


reactivateCounterpartyRequest
    :: Form ReactivateCounterpartyField
    -> Either [FieldError ReactivateCounterpartyField] ReactivateCounterpartyRequest
reactivateCounterpartyRequest form =
    toEither
        ( ReactivateCounterpartyRequest
            <$> text form ReactivateCounterpartyCounterparty
            <*> text form ReactivateCounterpartyReason
        )


reactivateCounterpartyUseCase
    :: Form ReactivateCounterpartyField
    -> Either [FieldError ReactivateCounterpartyField] (UseCase ReactivateCounterpartyResponse)
reactivateCounterpartyUseCase form = (\r env s -> reactivateCounterparty env s r) <$> reactivateCounterpartyRequest form
