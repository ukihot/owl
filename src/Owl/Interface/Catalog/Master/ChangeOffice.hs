-- | 文言：拠点の変更（FR-MST-001）。
module Owl.Interface.Catalog.Master.ChangeOffice
    ( changeOfficeTitle
    , changeOfficeFieldLabel
    , changeOfficeDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.ChangeOffice (ChangeOfficeField (..))


changeOfficeTitle :: Language -> Text
changeOfficeTitle = \case
    English -> "Change an office"
    Japanese -> "拠点の変更"


changeOfficeFieldLabel :: Language -> ChangeOfficeField -> Text
changeOfficeFieldLabel = \case
    English -> \case
        ChangeOfficeOffice -> "Office"
        ChangeOfficeName -> "Name"
        ChangeOfficePostalCode -> "Postal code (optional)"
        ChangeOfficeAddress -> "Address"
        ChangeOfficeOpenedOn -> "Opened on"
        ChangeOfficeReason -> "Reason"
    Japanese -> \case
        ChangeOfficeOffice -> "拠点"
        ChangeOfficeName -> "名称"
        ChangeOfficePostalCode -> "郵便番号（任意）"
        ChangeOfficeAddress -> "所在地"
        ChangeOfficeOpenedOn -> "開設日"
        ChangeOfficeReason -> "理由"


changeOfficeDoneText :: Language -> Text -> Text
changeOfficeDoneText = \case
    English -> \x -> "Changed office " <> x <> "."
    Japanese -> \x -> "拠点 " <> x <> " を変更しました。"
