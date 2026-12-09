-- | 文言：取引先の変更（FR-MST-004 AC-095）。
module Owl.Interface.Catalog.Master.ChangeCounterparty
    ( changeCounterpartyTitle
    , changeCounterpartyFieldLabel
    , changeCounterpartyDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.ChangeCounterparty (ChangeCounterpartyField (..))


changeCounterpartyTitle :: Language -> Text
changeCounterpartyTitle = \case
    English -> "Change a counterparty"
    Japanese -> "取引先の変更"


changeCounterpartyFieldLabel :: Language -> ChangeCounterpartyField -> Text
changeCounterpartyFieldLabel = \case
    English -> \case
        ChangeCounterpartyCounterparty -> "Counterparty"
        ChangeCounterpartyName -> "Name"
        ChangeCounterpartyKana -> "Reading (optional)"
        ChangeCounterpartyRegistration -> "Invoice registration number (optional)"
        ChangeCounterpartyRoles -> "Roles (customer, supplier, other)"
        ChangeCounterpartyReason -> "Reason"
    Japanese -> \case
        ChangeCounterpartyCounterparty -> "取引先"
        ChangeCounterpartyName -> "名称"
        ChangeCounterpartyKana -> "フリガナ（任意）"
        ChangeCounterpartyRegistration -> "登録番号（任意）"
        ChangeCounterpartyRoles -> "取引の区分（customer・supplier・other）"
        ChangeCounterpartyReason -> "理由"


changeCounterpartyDoneText :: Language -> Text -> Text
changeCounterpartyDoneText = \case
    English -> \x -> "Changed counterparty " <> x <> "."
    Japanese -> \x -> "取引先 " <> x <> " を変更しました。"
