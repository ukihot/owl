-- | コントローラー：拠点の変更（FR-MST-001）。入力欄を 'ChangeOfficeRequest' に詰め替える。
module Owl.Interface.Controller.Master.ChangeOffice
    ( ChangeOfficeField (..)
    , changeOfficeFields
    , changeOfficeRequest
    , changeOfficeUseCase
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Command.Master.ChangeOffice (changeOffice)
import Owl.Application.Port.Master.ChangeOffice
import Owl.Application.Port.Resolve.Input (OfficeRequest (..))
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data ChangeOfficeField
    = ChangeOfficeOffice
    | ChangeOfficeName
    | ChangeOfficePostalCode
    | ChangeOfficeAddress
    | ChangeOfficeOpenedOn
    | ChangeOfficeReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
changeOfficeFields :: Text -> Text -> Maybe Text -> Text -> Day -> [(ChangeOfficeField, Text)]
changeOfficeFields office name postal address opened =
    [ (ChangeOfficeOffice, office)
    , (ChangeOfficeName, name)
    , (ChangeOfficePostalCode, fromMaybe mempty postal)
    , (ChangeOfficeAddress, address)
    , (ChangeOfficeOpenedOn, showDay opened)
    , (ChangeOfficeReason, mempty)
    ]


changeOfficeRequest
    :: Form ChangeOfficeField -> Either [FieldError ChangeOfficeField] ChangeOfficeRequest
changeOfficeRequest form =
    toEither
        ( ChangeOfficeRequest
            <$> text form ChangeOfficeOffice
            <*> ( OfficeRequest
                    <$> text form ChangeOfficeName
                    <*> optional form ChangeOfficePostalCode
                    <*> text form ChangeOfficeAddress
                    <*> date form ChangeOfficeOpenedOn
                )
            <*> text form ChangeOfficeReason
        )


changeOfficeUseCase
    :: Form ChangeOfficeField -> Either [FieldError ChangeOfficeField] (UseCase ChangeOfficeResponse)
changeOfficeUseCase form = (\r env s -> changeOffice env s r) <$> changeOfficeRequest form
