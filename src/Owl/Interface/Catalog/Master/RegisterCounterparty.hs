-- | 文言：取引先の追加（FR-MST-004）。
module Owl.Interface.Catalog.Master.RegisterCounterparty
    ( registerCounterpartyTitle
    , registerCounterpartyFieldLabel
    , registerCounterpartyDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.RegisterCounterparty (RegisterCounterpartyField (..))


registerCounterpartyTitle :: Language -> Text
registerCounterpartyTitle = \case
    English -> "Add a counterparty"
    Japanese -> "取引先の追加"


registerCounterpartyFieldLabel :: Language -> RegisterCounterpartyField -> Text
registerCounterpartyFieldLabel = \case
    English -> \case
        RegisterCounterpartyName -> "Name"
        RegisterCounterpartyKana -> "Reading (optional)"
        RegisterCounterpartyRegistration -> "Invoice registration number (optional)"
        RegisterCounterpartyRoles -> "Roles (customer, supplier, other)"
    Japanese -> \case
        RegisterCounterpartyName -> "名称"
        RegisterCounterpartyKana -> "フリガナ（任意）"
        RegisterCounterpartyRegistration -> "登録番号（任意）"
        RegisterCounterpartyRoles -> "取引の区分（customer・supplier・other）"


registerCounterpartyDoneText :: Language -> Text -> Text
registerCounterpartyDoneText = \case
    English -> \x -> "Added counterparty " <> x <> "."
    Japanese -> \x -> "取引先 " <> x <> " を追加しました。"
