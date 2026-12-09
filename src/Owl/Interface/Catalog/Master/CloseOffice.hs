-- | 文言：部署の閉鎖（FR-MST-001）。
module Owl.Interface.Catalog.Master.CloseOffice
    ( closeOfficeTitle
    , closeOfficeFieldLabel
    , closeOfficeDoneText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.CloseOffice (CloseOfficeField (..))


closeOfficeTitle :: Language -> Text
closeOfficeTitle = \case
    English -> "Close an office"
    Japanese -> "部署の閉鎖"


closeOfficeFieldLabel :: Language -> CloseOfficeField -> Text
closeOfficeFieldLabel = \case
    English -> \case
        CloseOfficeOffice -> "Office"
        CloseOfficeClosedOn -> "Closed on"
        CloseOfficeSuccessor -> "Next primary office (when closing the primary)"
        CloseOfficeReason -> "Reason"
    Japanese -> \case
        CloseOfficeOffice -> "部署"
        CloseOfficeClosedOn -> "閉鎖日"
        CloseOfficeSuccessor -> "後継の主たる部署（主たる部署を閉じるとき）"
        CloseOfficeReason -> "理由"


closeOfficeDoneText :: Language -> Text -> Text
closeOfficeDoneText = \case
    English -> \x -> "Closed office " <> x <> "."
    Japanese -> \x -> "部署 " <> x <> " を閉鎖しました。"
