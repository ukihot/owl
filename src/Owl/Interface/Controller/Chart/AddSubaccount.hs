-- | コントローラー：補助科目の追加（FR-MST-003）。入力欄を 'AddSubaccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.AddSubaccount
    ( AddSubaccountField (..)
    , addSubaccountFields
    , addSubaccountRequest
    , addSubaccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.AddSubaccount (addSubaccount)
import Owl.Application.Port.Chart.AddSubaccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data AddSubaccountField
    = AddSubaccountAccount
    | AddSubaccountCode
    | AddSubaccountName
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
addSubaccountFields :: Text -> [(AddSubaccountField, Text)]
addSubaccountFields account =
    [ (AddSubaccountAccount, account)
    , (AddSubaccountCode, mempty)
    , (AddSubaccountName, mempty)
    ]


addSubaccountRequest
    :: Form AddSubaccountField -> Either [FieldError AddSubaccountField] AddSubaccountRequest
addSubaccountRequest form =
    toEither
        ( AddSubaccountRequest
            <$> text form AddSubaccountAccount
            <*> text form AddSubaccountCode
            <*> text form AddSubaccountName
        )


addSubaccountUseCase
    :: Form AddSubaccountField -> Either [FieldError AddSubaccountField] (UseCase AddSubaccountResponse)
addSubaccountUseCase form = (\r env s -> addSubaccount env s r) <$> addSubaccountRequest form
