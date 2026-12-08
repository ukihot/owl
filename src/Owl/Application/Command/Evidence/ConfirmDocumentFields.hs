-- | 証憑の記載事項の確認（FR-EVD-010, E6）。確認の訂正は新しい確認として記録し、前の確認を残す。
module Owl.Application.Command.Evidence.ConfirmDocumentFields
    ( confirmDocumentFields
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)

import Data.Text qualified as T

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.ConfirmDocumentFields
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)
import Owl.Domain.Evidence (DocumentFields (..), EvidenceCommand (..))
import Owl.Domain.Shared.Money (Currency (..), Money (..))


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
            DocumentFields
                { dfTransactionDate = cfTransactionDate request
                , dfIssueDate = cfIssueDate request
                , dfAmount = Money JPY <$> cfAmount request
                , dfCounterpartyName = written (cfCounterpartyName request)
                , dfIssuer = written (cfIssuer request)
                , dfRecipient = written (cfRecipient request)
                , dfRegistrationNumber = written (cfRegistrationNumber request)
                }


-- | 空白だけの文字列は記載なしとする。
written :: Maybe Text -> Maybe Text
written = (>>= \t -> let s = T.strip t in if T.null s then Nothing else Just s)
