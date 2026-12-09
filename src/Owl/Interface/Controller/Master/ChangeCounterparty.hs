-- | コントローラー：取引先の変更（FR-MST-004 AC-095）。入力欄を 'ChangeCounterpartyRequest' に詰め替える。
module Owl.Interface.Controller.Master.ChangeCounterparty
    ( ChangeCounterpartyField (..)
    , changeCounterpartyFields
    , changeCounterpartyRequest
    , changeCounterpartyUseCase
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Owl.Application.Command.Master.ChangeCounterparty (changeCounterparty)
import Owl.Application.Port.Master.ChangeCounterparty
import Owl.Application.Port.Resolve.Input (CounterpartyRequest (..))
import Owl.Domain.Counterparty (CounterpartyRole)
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Catalog.Token (roleTokens, tokensOf)
import Owl.Interface.Controller.Form


data ChangeCounterpartyField
    = ChangeCounterpartyCounterparty
    | ChangeCounterpartyName
    | ChangeCounterpartyKana
    | ChangeCounterpartyRegistration
    | ChangeCounterpartyRoles
    | ChangeCounterpartyReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
changeCounterpartyFields
    :: Text -> Text -> Maybe Text -> Maybe Text -> [CounterpartyRole] -> [(ChangeCounterpartyField, Text)]
changeCounterpartyFields counterparty name kana registration roles =
    [ (ChangeCounterpartyCounterparty, counterparty)
    , (ChangeCounterpartyName, name)
    , (ChangeCounterpartyKana, fromMaybe mempty kana)
    , (ChangeCounterpartyRegistration, fromMaybe mempty registration)
    , (ChangeCounterpartyRoles, tokensOf roleTokens roles)
    , (ChangeCounterpartyReason, mempty)
    ]


changeCounterpartyRequest
    :: Form ChangeCounterpartyField
    -> Either [FieldError ChangeCounterpartyField] ChangeCounterpartyRequest
changeCounterpartyRequest form =
    toEither
        ( ChangeCounterpartyRequest
            <$> text form ChangeCounterpartyCounterparty
            <*> ( CounterpartyRequest
                    <$> text form ChangeCounterpartyName
                    <*> optional form ChangeCounterpartyKana
                    <*> optional form ChangeCounterpartyRegistration
                    <*> choices form ChangeCounterpartyRoles roleTokens
                )
            <*> text form ChangeCounterpartyReason
        )


changeCounterpartyUseCase
    :: Form ChangeCounterpartyField
    -> Either [FieldError ChangeCounterpartyField] (UseCase ChangeCounterpartyResponse)
changeCounterpartyUseCase form = (\r env s -> changeCounterparty env s r) <$> changeCounterpartyRequest form
