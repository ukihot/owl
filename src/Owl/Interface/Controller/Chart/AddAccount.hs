-- | コントローラー：科目の追加（FR-ACC-001 FR-MST-002）。入力欄を 'AddAccountRequest' に詰め替える。
module Owl.Interface.Controller.Chart.AddAccount
    ( AddAccountField (..)
    , addAccountFields
    , addAccountRequest
    , addAccountUseCase
    )
where

import Data.Text (Text)

import Owl.Application.Command.Chart.AddAccount (addAccount)
import Owl.Application.Port.Chart.AddAccount
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Catalog.Token (tokenOf)
import Owl.Interface.Controller.Form


data AddAccountField
    = AddAccountCode
    | AddAccountName
    | AddAccountParent
    | AddAccountPostable
    | AddAccountContra
    | AddAccountOpenItem
    | AddAccountReconcilable
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
addAccountFields :: Text -> [(AddAccountField, Text)]
addAccountFields parent =
    [ (AddAccountCode, mempty)
    , (AddAccountName, mempty)
    , (AddAccountParent, parent)
    , (AddAccountPostable, tokenOf yesNo True)
    , (AddAccountContra, tokenOf yesNo False)
    , (AddAccountOpenItem, tokenOf yesNo False)
    , (AddAccountReconcilable, tokenOf yesNo False)
    ]


addAccountRequest :: Form AddAccountField -> Either [FieldError AddAccountField] AddAccountRequest
addAccountRequest form =
    toEither
        ( AddAccountRequest
            <$> text form AddAccountCode
            <*> text form AddAccountName
            <*> text form AddAccountParent
            <*> choice form AddAccountPostable yesNo
            <*> choice form AddAccountContra yesNo
            <*> choice form AddAccountOpenItem yesNo
            <*> choice form AddAccountReconcilable yesNo
        )


addAccountUseCase
    :: Form AddAccountField -> Either [FieldError AddAccountField] (UseCase AddAccountResponse)
addAccountUseCase form = (\r env s -> addAccount env s r) <$> addAccountRequest form
