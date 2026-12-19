-- | 証憑の記載事項の確認（FR-EVD-010, E6）。確認の訂正は新しい確認として記録し、前の確認を残す。
module Application.Command.Evidence.ConfirmDocumentFields
    ( confirmDocumentFields
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)

import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.ConfirmDocumentFields
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Domain.Book (BookCommand (..), BookState, bookEvidence)
import Domain.Evidence (DocumentFields (..), EvidenceCommand (..), TaxRateAmount (..))
import Domain.Shared.Money (Currency (..), Money (..))


confirmDocumentFields
    :: CommandEnv
    -> BookState
    -> ConfirmDocumentFieldsRequest
    -> Either AppError (Committed ConfirmDocumentFieldsResponse)
confirmDocumentFields env state request = do
    evidence <- requested (resolved (resolveEvidence (bookEvidence state) (cfEvidence request)))
    committed <- commitCommands env state (WriteEvidence (ConfirmDocumentFields evidence fields) :| [])
    pure
        (respond committed (ConfirmDocumentFieldsResponse . flip displayEvidenceIn evidence . bookEvidence))
    where
        fields =
            DocumentFields {
                dfTransactionDate = cfTransactionDate request
                , dfIssueDate = cfIssueDate request
                , dfAmount = Money JPY <$> cfAmount request
                , dfCounterpartyName = written (cfCounterpartyName request)
                , dfIssuer = written (cfIssuer request)
                , dfRecipient = written (cfRecipient request)
                , dfRegistrationNumber = written (cfRegistrationNumber request)
                , dfContent = written (cfContent request)
                , dfTaxBreakdown =
                    fmap
                        (map (\(rate, taxable, tax) -> TaxRateAmount rate (Money JPY taxable) (Money JPY tax)))
                        (cfTaxBreakdown request)
                }


-- | 空白だけの文字列は記載なしとする。
written :: Maybe Text -> Maybe Text
written = (>>= \t -> let s = T.strip t in if T.null s then Nothing else Just s)
