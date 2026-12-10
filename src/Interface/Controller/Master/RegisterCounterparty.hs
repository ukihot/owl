-- | コントローラー：取引先の追加（FR-MST-004）。入力欄を 'RegisterCounterpartyRequest' に詰め替える。
module Interface.Controller.Master.RegisterCounterparty
    ( RegisterCounterpartyField (..)
    , registerCounterpartyFields
    , registerCounterpartyRequest
    , registerCounterpartyUseCase
    )
where

import Data.Text (Text)

import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Port.Master.RegisterCounterparty
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Domain.Shared.Validation (toEither)
import Interface.Catalog.Token (defaultRoles, roleTokens, tokensOf)
import Interface.Controller.Form


data RegisterCounterpartyField
    = RegisterCounterpartyName
    | RegisterCounterpartyKana
    | RegisterCounterpartyRegistration
    | RegisterCounterpartyRoles
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
registerCounterpartyFields :: [(RegisterCounterpartyField, Text)]
registerCounterpartyFields =
    [ (RegisterCounterpartyName, mempty)
    , (RegisterCounterpartyKana, mempty)
    , (RegisterCounterpartyRegistration, mempty)
    , (RegisterCounterpartyRoles, tokensOf roleTokens defaultRoles)
    ]


registerCounterpartyRequest
    :: Form RegisterCounterpartyField
    -> Either [FieldError RegisterCounterpartyField] RegisterCounterpartyRequest
registerCounterpartyRequest form =
    toEither
        ( RegisterCounterpartyRequest
            <$> ( CounterpartyRequest
                    <$> text form RegisterCounterpartyName
                    <*> optional form RegisterCounterpartyKana
                    <*> optional form RegisterCounterpartyRegistration
                    <*> choices form RegisterCounterpartyRoles roleTokens
                )
        )


registerCounterpartyUseCase
    :: Form RegisterCounterpartyField
    -> Either [FieldError RegisterCounterpartyField] (UseCase RegisterCounterpartyResponse)
registerCounterpartyUseCase form = (\r env s -> registerCounterparty env s r) <$> registerCounterpartyRequest form
