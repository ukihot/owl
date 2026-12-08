-- | あらゆる記録への参照（設計書 5.5）。
module Owl.Domain.Shared.Ref
    ( EntityRef (..)
    , displayRef
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Owl.Domain.Shared.Id


data EntityRef
    = RefEvidence (Id 'KEvidence)
    | RefObservation (Id 'KObservation)
    | RefFact (Id 'KFact)
    | RefPolicy PolicyRef
    | RefAssessment (Id 'KAssessment)
    | RefDecision (Id 'KDecision)
    | RefJournal (Id 'KJournal)
    | RefLine LineId
    | RefClearing (Id 'KClearing)
    | RefReconciliation (Id 'KReconciliation)
    | RefResource (Id 'KResource)
    | RefImport (Id 'KImport)
    | RefAccount (Id 'KAccount)
    | RefClose (Id 'KClose)
    | RefReport (Id 'KReport)
    | RefOffice (Id 'KOffice)
    | RefCounterparty (Id 'KCounterparty)
    | RefSubaccount (Id 'KSubaccount)
    deriving stock (Data, Eq, Generic, Ord, Show)


displayRef :: EntityRef -> Text
displayRef = \case
    RefEvidence i -> displayId i
    RefObservation i -> displayId i
    RefFact i -> displayId i
    RefPolicy i -> displayPolicyRef i
    RefAssessment i -> displayId i
    RefDecision i -> displayId i
    RefJournal i -> displayId i
    RefLine (LineId i n) -> displayId i <> "/" <> T.show n
    RefClearing i -> displayId i
    RefReconciliation i -> displayId i
    RefResource i -> displayId i
    RefImport i -> displayId i
    RefAccount i -> displayId i
    RefClose i -> displayId i
    RefReport i -> displayId i
    RefOffice i -> displayId i
    RefCounterparty i -> displayId i
    RefSubaccount i -> displayId i
