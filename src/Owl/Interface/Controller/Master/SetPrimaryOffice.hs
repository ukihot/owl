-- | コントローラー：主たる拠点の切替（FR-MST-001）。入力欄を 'SetPrimaryOfficeRequest' に詰め替える。
module Owl.Interface.Controller.Master.SetPrimaryOffice
    ( SetPrimaryOfficeField (..)
    , setPrimaryOfficeFields
    , setPrimaryOfficeRequest
    , setPrimaryOfficeUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Master.SetPrimaryOffice (setPrimaryOffice)
import Owl.Application.Port.Master.SetPrimaryOffice
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data SetPrimaryOfficeField
    = SetPrimaryOfficeOffice
    | SetPrimaryOfficeReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
setPrimaryOfficeFields :: Text -> [(SetPrimaryOfficeField, Text)]
setPrimaryOfficeFields office =
    [ (SetPrimaryOfficeOffice, office)
    , (SetPrimaryOfficeReason, mempty)
    ]


setPrimaryOfficeRequest
    :: Form SetPrimaryOfficeField -> Either [FieldError SetPrimaryOfficeField] SetPrimaryOfficeRequest
setPrimaryOfficeRequest form =
    toEither
        (SetPrimaryOfficeRequest <$> text form SetPrimaryOfficeOffice <*> text form SetPrimaryOfficeReason)


setPrimaryOfficeUseCase
    :: Form SetPrimaryOfficeField
    -> Either [FieldError SetPrimaryOfficeField] (UseCase SetPrimaryOfficeResponse)
setPrimaryOfficeUseCase form = (\r env s -> setPrimaryOffice env s r) <$> setPrimaryOfficeRequest form
