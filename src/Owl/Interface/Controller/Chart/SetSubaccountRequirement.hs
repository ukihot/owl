-- | コントローラー：補助科目の指定（FR-MST-003）。入力欄を 'SetSubaccountRequirementRequest' に詰め替える。
module Owl.Interface.Controller.Chart.SetSubaccountRequirement
    ( SetSubaccountRequirementField (..)
    , setSubaccountRequirementFields
    , setSubaccountRequirementRequest
    , setSubaccountRequirementUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.SetSubaccountRequirement (setSubaccountRequirement)
import Owl.Application.Port.Chart.SetSubaccountRequirement
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Catalog.Token (tokenOf)
import Owl.Interface.Controller.Form


data SetSubaccountRequirementField
    = SetSubaccountRequirementAccount
    | SetSubaccountRequirementRequired
    | SetSubaccountRequirementReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
setSubaccountRequirementFields :: Text -> Bool -> [(SetSubaccountRequirementField, Text)]
setSubaccountRequirementFields code isRequired =
    [ (SetSubaccountRequirementAccount, code)
    , (SetSubaccountRequirementRequired, tokenOf yesNo isRequired)
    , (SetSubaccountRequirementReason, mempty)
    ]


setSubaccountRequirementRequest
    :: Form SetSubaccountRequirementField
    -> Either [FieldError SetSubaccountRequirementField] SetSubaccountRequirementRequest
setSubaccountRequirementRequest form =
    toEither
        ( SetSubaccountRequirementRequest
            <$> text form SetSubaccountRequirementAccount
            <*> choice form SetSubaccountRequirementRequired yesNo
            <*> text form SetSubaccountRequirementReason
        )


setSubaccountRequirementUseCase
    :: Form SetSubaccountRequirementField
    -> Either [FieldError SetSubaccountRequirementField] (UseCase SetSubaccountRequirementResponse)
setSubaccountRequirementUseCase form = (\r env s -> setSubaccountRequirement env s r) <$> setSubaccountRequirementRequest form
