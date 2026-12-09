-- | 文言：部署の追加（FR-MST-001）。
module Owl.Interface.Catalog.Master.RegisterOffice
    ( registerOfficeTitle
    , registerOfficeFieldLabel
    , registerOfficeDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.RegisterOffice (RegisterOfficeField (..))


registerOfficeTitle :: Language -> Text
registerOfficeTitle = \case
    English -> "Add an office"
    Japanese -> "部署の追加"


registerOfficeFieldLabel :: Language -> RegisterOfficeField -> Text
registerOfficeFieldLabel = \case
    English -> \case
        RegisterOfficeName -> "Name"
        RegisterOfficePostalCode -> "Postal code (optional)"
        RegisterOfficeAddress -> "Address"
        RegisterOfficeOpenedOn -> "Opened on"
    Japanese -> \case
        RegisterOfficeName -> "名称"
        RegisterOfficePostalCode -> "郵便番号（任意）"
        RegisterOfficeAddress -> "所在地"
        RegisterOfficeOpenedOn -> "開設日"


registerOfficeDoneText :: Language -> Text -> Text
registerOfficeDoneText = \case
    English -> \x -> "Added office " <> x <> "."
    Japanese -> \x -> "部署 " <> x <> " を追加しました。"
