{-# LANGUAGE TemplateHaskell #-}

{- | 文言：外部形式への出力（@owl export@、設計書 10.4）。
文言の正本は @messages/export/export/@ の JSON 定義。
-}
module Interface.Catalog.Export.Export
    ( copyNotOriginalText
    , plaintextWarningText
    , writtenText
    , omissionDecisionRationaleText
    , omissionRelationsText
    , omissionEvidenceOriginalsText
    , omissionFigureContributionsText
    , omissionOtherAggregatesText
    , omissionRecordDetailsText
    , omissionHledgerDetailsText
    , omissionAdvisorMappingText
    , unsupportedScopeText
    , omissionUnknownText
    , noBookText
    , divergedText
    , unknownPeriodText
    , badReferenceText
    , noFinalizedReportText
    , reportNotInScopeText
    , unknownReportText
    , unknownAccountText
    , unknownCounterpartyText
    , unknownSubaccountText
    , unsupportedFormatText
    , historyFailedText
    , outputExistsText
    , outputInsideBookText
    , outputParentMissingText
    , outputIsDirectoryText
    , outputWriteFailedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/export/export", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


copyNotOriginalText, plaintextWarningText :: Language -> Text
copyNotOriginalText = copyNotOriginal . localeOf
plaintextWarningText = plaintextWarning . localeOf


writtenText :: Language -> Text -> Int -> Text
writtenText lang path count = written (localeOf lang) count path


omissionDecisionRationaleText
    , omissionRelationsText
    , omissionEvidenceOriginalsText
        :: Language -> Text
omissionDecisionRationaleText = omissionDecisionRationale . localeOf
omissionRelationsText = omissionRelations . localeOf
omissionEvidenceOriginalsText = omissionEvidenceOriginals . localeOf


omissionFigureContributionsText
    , omissionOtherAggregatesText
    , omissionRecordDetailsText
    , omissionHledgerDetailsText
    , omissionAdvisorMappingText
    , unsupportedScopeText
        :: Language -> Text
omissionFigureContributionsText = omissionFigureContributions . localeOf
omissionOtherAggregatesText = omissionOtherAggregates . localeOf
omissionRecordDetailsText = omissionRecordDetails . localeOf
omissionHledgerDetailsText = omissionHledgerDetails . localeOf
omissionAdvisorMappingText = omissionAdvisorMapping . localeOf
unsupportedScopeText = unsupportedScope . localeOf


omissionUnknownText :: Language -> Text -> Text
omissionUnknownText = omissionUnknown . localeOf


noBookText, divergedText, noFinalizedReportText, reportNotInScopeText :: Language -> Text
noBookText = noBook . localeOf
divergedText = diverged . localeOf
noFinalizedReportText = noFinalizedReport . localeOf
reportNotInScopeText = reportNotInScope . localeOf


unknownPeriodText, badReferenceText :: Language -> Text -> Text
unknownPeriodText = unknownPeriod . localeOf
badReferenceText = badReference . localeOf


unknownReportText, unknownAccountText, unknownCounterpartyText :: Language -> Text
unknownReportText = unknownReport . localeOf
unknownAccountText = unknownAccount . localeOf
unknownCounterpartyText = unknownCounterparty . localeOf


unknownSubaccountText, unsupportedFormatText, historyFailedText :: Language -> Text
unknownSubaccountText = unknownSubaccount . localeOf
unsupportedFormatText = unsupportedFormat . localeOf
historyFailedText = historyFailed . localeOf


outputExistsText, outputInsideBookText, outputParentMissingText :: Language -> Text -> Text
outputExistsText = outputExists . localeOf
outputInsideBookText = outputInsideBook . localeOf
outputParentMissingText = outputParentMissing . localeOf


outputIsDirectoryText, outputWriteFailedText :: Language -> Text -> Text
outputIsDirectoryText = outputIsDirectory . localeOf
outputWriteFailedText = outputWriteFailed . localeOf
