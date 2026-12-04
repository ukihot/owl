-- | コントローラー：単純な取引の一括記録（要件 7.1）。入力欄を 'RecordTransactionRequest' に詰め替える。
module Owl.Interface.Controller.Transaction.RecordTransaction
    ( TransactionField (..)
    , transactionFields
    , transactionRequest
    , transactionUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Catalog.Token
    ( defaultFactKind
    , defaultPost
    , defaultTreatment
    , factKindTokens
    , tokenOf
    , treatmentTokens
    )
import Owl.Interface.Controller.Form


data TransactionField
    = KindField
    | DateField
    | DescriptionField
    | CounterpartyField
    | AmountField
    | DebitField
    | CreditField
    | TreatmentField
    | ReasonField
    | ManualReasonField
    | PostField
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値。今日の日付の経費を、そのまま確定する。
transactionFields :: Day -> [(TransactionField, Text)]
transactionFields today =
    [ (KindField, tokenOf factKindTokens defaultFactKind)
    , (DateField, showDay today)
    , (DescriptionField, mempty)
    , (CounterpartyField, mempty)
    , (AmountField, mempty)
    , (DebitField, mempty)
    , (CreditField, mempty)
    , (TreatmentField, tokenOf treatmentTokens defaultTreatment)
    , (ReasonField, mempty)
    , (ManualReasonField, mempty)
    , (PostField, tokenOf yesNo defaultPost)
    ]


transactionRequest
    :: Form TransactionField -> Either [FieldError TransactionField] RecordTransactionRequest
transactionRequest form =
    toEither
        ( RecordTransactionRequest
            <$> choice form KindField factKindTokens
            <*> date form DateField
            <*> text form DescriptionField
            <*> optional form CounterpartyField
            <*> amount form AmountField
            <*> text form DebitField
            <*> text form CreditField
            <*> choice form TreatmentField treatmentTokens
            <*> optional form ReasonField
            <*> text form ManualReasonField
            <*> pure []
            <*> choice form PostField yesNo
        )


transactionUseCase
    :: Form TransactionField -> Either [FieldError TransactionField] (UseCase RecordTransactionResponse)
transactionUseCase form = (\r env s -> recordTransaction env s r) <$> transactionRequest form
