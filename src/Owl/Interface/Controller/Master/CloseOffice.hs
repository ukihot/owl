-- | コントローラー：部署の閉鎖（FR-MST-001）。入力欄を 'CloseOfficeRequest' に詰め替える。
module Owl.Interface.Controller.Master.CloseOffice
    ( CloseOfficeField (..)
    , closeOfficeFields
    , closeOfficeRequest
    , closeOfficeUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Command.Master.CloseOffice (closeOffice)
import Owl.Application.Port.Master.CloseOffice
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


data CloseOfficeField
    = CloseOfficeOffice
    | CloseOfficeClosedOn
    | CloseOfficeSuccessor
    | CloseOfficeReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ項目の今の値）。
closeOfficeFields :: Text -> Day -> [(CloseOfficeField, Text)]
closeOfficeFields office today =
    [ (CloseOfficeOffice, office)
    , (CloseOfficeClosedOn, showDay today)
    , (CloseOfficeSuccessor, mempty)
    , (CloseOfficeReason, mempty)
    ]


closeOfficeRequest
    :: Form CloseOfficeField -> Either [FieldError CloseOfficeField] CloseOfficeRequest
closeOfficeRequest form =
    toEither
        ( CloseOfficeRequest
            <$> text form CloseOfficeOffice
            <*> date form CloseOfficeClosedOn
            <*> optional form CloseOfficeSuccessor
            <*> text form CloseOfficeReason
        )


closeOfficeUseCase
    :: Form CloseOfficeField -> Either [FieldError CloseOfficeField] (UseCase CloseOfficeResponse)
closeOfficeUseCase form = (\r env s -> closeOffice env s r) <$> closeOfficeRequest form
