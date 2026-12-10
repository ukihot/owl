-- | コントローラー：拠点の追加（FR-MST-001）。入力欄を 'RegisterOfficeRequest' に詰め替える。
module Interface.Controller.Master.RegisterOffice
    ( RegisterOfficeField (..)
    , registerOfficeFields
    , registerOfficeRequest
    , registerOfficeUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Port.Master.RegisterOffice
import Application.Port.Resolve.Input (OfficeRequest (..))
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data RegisterOfficeField
    = RegisterOfficeName
    | RegisterOfficePostalCode
    | RegisterOfficeAddress
    | RegisterOfficeOpenedOn
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
registerOfficeFields :: Day -> [(RegisterOfficeField, Text)]
registerOfficeFields today =
    [ (RegisterOfficeName, mempty)
    , (RegisterOfficePostalCode, mempty)
    , (RegisterOfficeAddress, mempty)
    , (RegisterOfficeOpenedOn, showDay today)
    ]


registerOfficeRequest
    :: Form RegisterOfficeField -> Either [FieldError RegisterOfficeField] RegisterOfficeRequest
registerOfficeRequest form =
    toEither
        ( RegisterOfficeRequest
            <$> ( OfficeRequest
                    <$> text form RegisterOfficeName
                    <*> optional form RegisterOfficePostalCode
                    <*> text form RegisterOfficeAddress
                    <*> date form RegisterOfficeOpenedOn
                )
        )


registerOfficeUseCase
    :: Form RegisterOfficeField -> Either [FieldError RegisterOfficeField] (UseCase RegisterOfficeResponse)
registerOfficeUseCase form = (\r env s -> registerOffice env s r) <$> registerOfficeRequest form
