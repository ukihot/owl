-- | 文言：主たる部署の切替（FR-MST-001）。
module Owl.Interface.Catalog.Master.SetPrimaryOffice
    ( setPrimaryOfficeTitle
    , setPrimaryOfficeFieldLabel
    , setPrimaryOfficeDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.SetPrimaryOffice (SetPrimaryOfficeField (..))


setPrimaryOfficeTitle :: Language -> Text
setPrimaryOfficeTitle = \case
    English -> "Make the primary office"
    Japanese -> "主たる部署の切替"


setPrimaryOfficeFieldLabel :: Language -> SetPrimaryOfficeField -> Text
setPrimaryOfficeFieldLabel = \case
    English -> \case
        SetPrimaryOfficeOffice -> "Office"
        SetPrimaryOfficeReason -> "Reason"
    Japanese -> \case
        SetPrimaryOfficeOffice -> "部署"
        SetPrimaryOfficeReason -> "理由"


setPrimaryOfficeDoneText :: Language -> Text -> Text
setPrimaryOfficeDoneText = \case
    English -> \x -> "Office " <> x <> " is now the primary office."
    Japanese -> \x -> "部署 " <> x <> " を主たる部署にしました。"
