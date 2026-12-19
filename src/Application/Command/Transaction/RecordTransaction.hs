{- | 単純な取引の一括記録（要件 7.1, UX-018）。

経済的事実・会計判断・仕訳は別々の記録として作られ、事実 → 判断 → 仕訳の由来が残る。
判断と仕訳の検証はすべてドメインが行う。
-}
module Application.Command.Transaction.RecordTransaction
    ( recordTransaction
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (UTCTime (..))

import Data.List.NonEmpty qualified as NE

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
import Application.Port.Resolve.Value
import Application.Port.Transaction.RecordTransaction
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookChart
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookLedger
    )
import Domain.Book.Account (Side (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Money (toMoney)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty


recordTransaction
    :: CommandEnv
    -> BookState
    -> RecordTransactionRequest
    -> Either AppError (Committed RecordTransactionResponse)
recordTransaction env state request = do
    (debit, credit, amount, recordReason, decisionReason, evidence, known) <-
        requested
            ( (,,,,,,)
                <$> resolved (resolveAccount (bookChart state) (rtDebit request))
                <*> resolved (resolveAccount (bookChart state) (rtCredit request))
                <*> resolved (resolveAmount (rtAmount request))
                <*> resolved (resolveReason "recordReason" (rtRecordReason request))
                <*> traverse (resolved . resolveReason "reason") (rtReason request)
                <*> traverse (resolved . resolveEvidence (bookEvidence state)) (rtEvidence request)
                <*> traverse (resolved . findCounterpartyByName (bookCounterparties state)) (rtCounterparty request)
            )
    let
        fact = freshId 1 env
        decision = freshId 2 env
        entry = freshId 3 env
        links = [freshId (3 + i) env | i <- [1 .. length evidence]]
        -- 名称に一致する取引先がなければ、同じ Tx で登録して参照する（設計書 6.23.2）
        newParty = freshId (4 + length evidence) env
        (party, registration) = case (rtCounterparty request, known) of
            (_, Just (Just existing)) -> (Just existing, [])
            (Just name, _) ->
                ( Just newParty
                ,
                    [ WriteCounterparty
                        ( Counterparty.RegisterCounterparty
                            newParty
                            (Counterparty.CounterpartyInput name Nothing Nothing (Counterparty.Other :| []))
                        )
                    ]
                )
            (Nothing, _) -> (Nothing, [])
        line account side =
            Journal.LineInput {
                Journal.liAccount = account
                , Journal.liSubaccount = Nothing
                , Journal.liSide = side
                , Journal.liAmount = amount
                , Journal.liCounterparty = party
                , Journal.liDueDate = Nothing
                , Journal.liMemo = Nothing
                , Journal.liResource = Nothing
                , Journal.liTags = emptyLineTags
                }
        content =
            Fact.FactContent {
                Fact.kind = rtKind request
                , Fact.dates = Fact.FactDates (rtDate request) Nothing Nothing Nothing Nothing
                , Fact.description = rtDescription request
                , Fact.counterparty = party
                , Fact.amount = toMoney amount
                , Fact.items = []
                , Fact.contract = Nothing
                }
        decisionInput =
            Decision.DecisionInput {
                Decision.inputSubjects = RefFact fact :| []
                , Decision.inputKind = Decision.Recognition
                , Decision.inputTreatment = rtTreatment request
                , Decision.inputOutcome = Decision.Postings (line debit Debit :| [line credit Credit]) Nothing
                , Decision.inputReason = decisionReason
                , Decision.inputBasisFacts = []
                , Decision.inputEstimates = []
                , Decision.inputCalculation = Nothing
                , Decision.inputActor = envActor env
                , Decision.inputDecidedOn = utctDay (envRecordedAt env)
                , Decision.inputEffectiveOn = rtDate request
                , Decision.inputManual = False
                , Decision.inputChange = Nothing
                , Decision.inputPeriodEffects = []
                , Decision.inputImpracticable = Nothing
                }
        target =
            Decision.JournalTarget {
                Decision.targetEntry = entry
                , Decision.targetKind = Journal.Regular
                , Decision.targetDescription = rtDescription request
                , Decision.targetPost = rtPost request
                , Decision.targetPostingKey = Nothing
                , Decision.targetReversals = []
                }
    committed <-
        commitCommands env state . NE.prependList registration $
            WriteFact
                (Fact.RecordFact (factKnowledge env Nothing) fact Fact.AsConfirmed (Fact.Manual recordReason) content)
                :| ( WriteDecision (Decision.RecordDecision decision decisionInput (Just target))
                        : [WriteEvidence (Evidence.LinkEvidence l (RefFact fact) e) | (l, e) <- zip links evidence]
                   )
    pure $
        respond committed $ \after ->
            RecordTransactionResponse
                (displayFactIn (bookFacts after) fact)
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry)
                (rtPost request)
