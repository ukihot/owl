{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳の業務規則による拒否（11.5, UX-012, 付録 D の E-JNL・E-ACC・E-MST・E-PRD）。

構成子ごとに、コード・何が起きたか（どの明細・どの科目か）・なぜ・どう直すかを示す。
摘要・取引先名・証憑の内容は出さない（NFR-SEC-007）。科目はコードと名前、記録は短縮 ID で示す。
文言の正本は @messages/failure/journal/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Journal
    ( journalExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Ledger.JournalEntry (JournalError (..), PostingKey (..))
import Domain.Master.Counterparty (CounterpartyProblem (..))
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Id (displayId)
import Domain.Shared.Money (Money (..))
import Interface.Catalog.Failure (Explanation (..), FailureLabels (..), listSeparator)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/journal"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


journalExplanation :: Language -> FailureLabels -> JournalError -> Explanation
journalExplanation lang labels e = Explanation (codeOf e) what why fix
    where
        (what, why, fix) = textOf lang labels e


codeOf :: JournalError -> Text
codeOf = \case
    EntryNotFound _ -> "E-SHR-003"
    DuplicateEntryId _ -> "E-JNL-010"
    NotDraft _ -> "E-JNL-011"
    LineNotFound _ _ -> "E-JNL-012"
    ReversalOnlyViaReverse -> "E-JNL-013"
    OriginKindMismatch -> "E-JNL-014"
    NoDebitLine -> "E-JNL-015"
    NoCreditLine -> "E-JNL-016"
    Unbalanced _ _ -> "E-JNL-001"
    UnknownAccountOnLine _ _ -> "E-JNL-003"
    AggregateAccountOnLine _ _ -> "E-ACC-002"
    InactiveAccountOnLine _ _ -> "E-JNL-004"
    SubaccountAccountMismatch {} -> "E-ACC-006"
    InactiveSubaccountOnLine _ _ -> "E-JNL-017"
    RequiredSubaccountMissing _ _ -> "E-ACC-007"
    CounterpartyUnavailableOnLine _ _ UnknownCounterparty -> "E-MST-003"
    CounterpartyUnavailableOnLine _ _ InactiveCounterparty -> "E-MST-004"
    OutsideFiscalYears _ -> "E-PRD-002"
    PeriodClosed _ -> "E-JNL-005"
    DuplicatePostingKey _ _ -> "E-JNL-006"
    PossibleDuplicate _ -> "E-JNL-009"
    OpeningNotOnFirstDay _ -> "E-JNL-018"
    OpeningExists _ -> "E-JNL-019"
    NotPosted _ -> "E-JNL-020"
    AlreadyReversed _ _ -> "E-JNL-007"
    CannotReverseReversal _ -> "E-JNL-021"
    ReversalBeforeOriginal _ -> "E-JNL-022"
    HasActiveClearings _ _ -> "E-JNL-008"
    HasActiveAdjustments _ _ -> "E-JNL-023"
    CannotAmendAdjustment _ -> "E-JNL-024"
    AmendmentBeforeOriginal _ -> "E-JNL-025"
    AmendmentOnlyViaCommand -> "E-JNL-026"
    CorrectionGroupMismatch _ -> "E-JNL-027"
    NoEffectiveChange -> "E-JNL-028"
    RequiredAxisMissing _ _ -> "E-MGT-001"
    AxisNotUsedOnLine _ _ -> "E-MGT-002"
    DimensionValueUnavailable _ _ _ -> "E-MGT-003"
    OfficeUnavailableOnLine _ _ -> "E-MGT-004"
    DepartmentUnavailableOnLine _ _ -> "E-MGT-005"


textOf :: Language -> FailureLabels -> JournalError -> (Text, Text, Text)
textOf lang FailureLabels {accountLabel = account, subaccountLabel = subaccount, entryLabel = entry} = \case
    EntryNotFound e ->
        ( entryNotFoundWhat locale (entry e)
        , entryNotFoundWhy locale
        , entryNotFoundFix locale
        )
    DuplicateEntryId e ->
        ( duplicateEntryIdWhat locale (entry e)
        , duplicateEntryIdWhy locale
        , duplicateEntryIdFix locale
        )
    NotDraft e ->
        ( notDraftWhat locale (entry e)
        , notDraftWhy locale
        , notDraftFix locale
        )
    LineNotFound e n ->
        ( lineNotFoundWhat locale (entry e) n
        , lineNotFoundWhy locale
        , lineNotFoundFix locale
        )
    ReversalOnlyViaReverse ->
        ( reversalOnlyViaReverseWhat locale
        , reversalOnlyViaReverseWhy locale
        , reversalOnlyViaReverseFix locale
        )
    OriginKindMismatch ->
        ( originKindMismatchWhat locale
        , originKindMismatchWhy locale
        , originKindMismatchFix locale
        )
    NoDebitLine ->
        ( noDebitLineWhat locale
        , noDebitLineWhy locale
        , noDebitLineFix locale
        )
    NoCreditLine ->
        ( noCreditLineWhat locale
        , noCreditLineWhy locale
        , noCreditLineFix locale
        )
    Unbalanced d c ->
        ( unbalancedWhat locale (money c) (money d)
        , unbalancedWhy locale
        , unbalancedFix locale
        )
    UnknownAccountOnLine n a ->
        ( unknownAccountOnLineWhat locale (account a) n
        , unknownAccountOnLineWhy locale
        , unknownAccountOnLineFix locale
        )
    AggregateAccountOnLine n a ->
        ( aggregateAccountOnLineWhat locale (account a) n
        , aggregateAccountOnLineWhy locale
        , aggregateAccountOnLineFix locale
        )
    InactiveAccountOnLine n a ->
        ( inactiveAccountOnLineWhat locale (account a) n
        , inactiveAccountOnLineWhy locale
        , inactiveAccountOnLineFix locale
        )
    SubaccountAccountMismatch n s a ->
        ( subaccountAccountMismatchWhat locale (account a) n (subaccount s)
        , subaccountAccountMismatchWhy locale
        , subaccountAccountMismatchFix locale
        )
    InactiveSubaccountOnLine n s ->
        ( inactiveSubaccountOnLineWhat locale n (subaccount s)
        , inactiveSubaccountOnLineWhy locale
        , inactiveSubaccountOnLineFix locale
        )
    RequiredSubaccountMissing n a ->
        ( requiredSubaccountMissingWhat locale (account a) n
        , requiredSubaccountMissingWhy locale
        , requiredSubaccountMissingFix locale
        )
    CounterpartyUnavailableOnLine n c UnknownCounterparty ->
        ( counterpartyUnknownOnLineWhat locale (displayId c) n
        , counterpartyUnknownOnLineWhy locale
        , counterpartyUnknownOnLineFix locale
        )
    CounterpartyUnavailableOnLine n c InactiveCounterparty ->
        ( counterpartyInactiveOnLineWhat locale (displayId c) n
        , counterpartyInactiveOnLineWhy locale
        , counterpartyInactiveOnLineFix locale
        )
    OutsideFiscalYears d ->
        ( outsideFiscalYearsWhat locale (T.show d)
        , outsideFiscalYearsWhy locale
        , outsideFiscalYearsFix locale
        )
    PeriodClosed (PeriodId p) ->
        ( periodClosedWhat locale p
        , periodClosedWhy locale
        , periodClosedFix locale
        )
    DuplicatePostingKey (PostingKey k) e ->
        ( duplicatePostingKeyWhat locale (entry e) k
        , duplicatePostingKeyWhy locale
        , duplicatePostingKeyFix locale
        )
    PossibleDuplicate es ->
        ( possibleDuplicateWhat locale (entries entry es)
        , possibleDuplicateWhy locale
        , possibleDuplicateFix locale
        )
    OpeningNotOnFirstDay d ->
        ( openingNotOnFirstDayWhat locale (T.show d)
        , openingNotOnFirstDayWhy locale
        , openingNotOnFirstDayFix locale
        )
    OpeningExists e ->
        ( openingExistsWhat locale (entry e)
        , openingExistsWhy locale
        , openingExistsFix locale
        )
    NotPosted e ->
        ( notPostedWhat locale (entry e)
        , notPostedWhy locale
        , notPostedFix locale
        )
    AlreadyReversed e r ->
        ( alreadyReversedWhat locale (entry e) (entry r)
        , alreadyReversedWhy locale
        , alreadyReversedFix locale
        )
    CannotReverseReversal e ->
        ( cannotReverseReversalWhat locale (entry e)
        , cannotReverseReversalWhy locale
        , cannotReverseReversalFix locale
        )
    ReversalBeforeOriginal d ->
        ( reversalBeforeOriginalWhat locale (T.show d)
        , reversalBeforeOriginalWhy locale
        , reversalBeforeOriginalFix locale
        )
    HasActiveClearings e cs ->
        ( hasActiveClearingsWhat locale (length cs) (entry e)
        , hasActiveClearingsWhy locale
        , hasActiveClearingsFix locale
        )
    HasActiveAdjustments e es ->
        ( hasActiveAdjustmentsWhat locale (entries entry es) (entry e)
        , hasActiveAdjustmentsWhy locale
        , hasActiveAdjustmentsFix locale
        )
    CannotAmendAdjustment e ->
        ( cannotAmendAdjustmentWhat locale (entry e)
        , cannotAmendAdjustmentWhy locale
        , cannotAmendAdjustmentFix locale
        )
    AmendmentBeforeOriginal d ->
        ( amendmentBeforeOriginalWhat locale (T.show d)
        , amendmentBeforeOriginalWhy locale
        , amendmentBeforeOriginalFix locale
        )
    AmendmentOnlyViaCommand ->
        ( amendmentOnlyViaCommandWhat locale
        , amendmentOnlyViaCommandWhy locale
        , amendmentOnlyViaCommandFix locale
        )
    CorrectionGroupMismatch es ->
        ( correctionGroupMismatchWhat locale (entries entry es)
        , correctionGroupMismatchWhy locale
        , correctionGroupMismatchFix locale
        )
    NoEffectiveChange ->
        ( noEffectiveChangeWhat locale
        , noEffectiveChangeWhy locale
        , noEffectiveChangeFix locale
        )
    RequiredAxisMissing n _ ->
        ( requiredAxisMissingWhat locale n
        , requiredAxisMissingWhy locale
        , requiredAxisMissingFix locale
        )
    AxisNotUsedOnLine n _ ->
        ( axisNotUsedOnLineWhat locale n
        , axisNotUsedOnLineWhy locale
        , axisNotUsedOnLineFix locale
        )
    DimensionValueUnavailable n _ _ ->
        ( dimensionValueUnavailableWhat locale n
        , dimensionValueUnavailableWhy locale
        , dimensionValueUnavailableFix locale
        )
    OfficeUnavailableOnLine n _ ->
        ( officeUnavailableOnLineWhat locale n
        , officeUnavailableOnLineWhy locale
        , officeUnavailableOnLineFix locale
        )
    DepartmentUnavailableOnLine n _ ->
        ( departmentUnavailableOnLineWhat locale n
        , departmentUnavailableOnLineWhy locale
        , departmentUnavailableOnLineFix locale
        )
    where
        locale = localeOf lang


money :: Money -> Text
money m = T.unwords [T.show (minor m), T.show (currency m)]


entries :: (a -> Text) -> [a] -> Text
entries label = T.intercalate listSeparator . map label
