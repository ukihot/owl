{- | 表示：外部形式への出力（@owl export@、設計書 10.4）。

平文であること、正本でないこと、外部形式で落ちる情報（FR-EXP-006）を
カタログの文言で示す。文言はここに書かない（UX-019）。
-}
module Interface.Presenter.Export.Export
    ( presentExportWarnings
    , presentExportError
    , presentExportFileError
    , presentExportWritten
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Infrastructure.OpenBook (ExportFileError (..))
import Interface.Catalog.Export.Export
import Interface.Catalog.Language (Language)
import Query.Export (ExportDocument (..), ExportError (..), ExportOmission (..))


-- | 実行時に必ず示す注意と欠落（標準エラーと、CSV・テキストの先頭コメント）。
presentExportWarnings :: Language -> ExportDocument -> [Text]
presentExportWarnings lang document =
    [copyNotOriginalText lang, plaintextWarningText lang]
        <> map (presentOmission lang) (documentOmissions document)


presentOmission :: Language -> ExportOmission -> Text
presentOmission lang = \case
    OmissionDecisionRationale -> omissionDecisionRationaleText lang
    OmissionRelations -> omissionRelationsText lang
    OmissionEvidenceOriginals -> omissionEvidenceOriginalsText lang
    OmissionFigureContributions -> omissionFigureContributionsText lang
    OmissionOtherAggregates -> omissionOtherAggregatesText lang
    OmissionRecordDetails -> omissionRecordDetailsText lang
    OmissionHledgerDetails -> omissionHledgerDetailsText lang
    OmissionAdvisorMapping -> omissionAdvisorMappingText lang


presentExportError :: Language -> ExportError -> Text
presentExportError lang = \case
    UnsupportedExportFormat _ -> unsupportedFormatText lang
    NoFinalizedReport -> noFinalizedReportText lang
    UnknownExportReport _ -> unknownReportText lang
    ReportNotInScope _ -> reportNotInScopeText lang
    UnknownExportAccount _ -> unknownAccountText lang
    UnknownExportCounterparty _ -> unknownCounterpartyText lang
    UnknownExportSubaccount _ -> unknownSubaccountText lang
    UnsupportedExportScope -> unsupportedScopeText lang


presentExportFileError :: Language -> ExportFileError -> Text
presentExportFileError lang = \case
    OutputExists path -> outputExistsText lang (T.pack path)
    OutputInsideBook path -> outputInsideBookText lang (T.pack path)
    OutputParentMissing path -> outputParentMissingText lang (T.pack path)
    OutputIsDirectory path -> outputIsDirectoryText lang (T.pack path)
    OutputWriteFailed path _ -> outputWriteFailedText lang (T.pack path)


presentExportWritten :: Language -> FilePath -> ExportDocument -> Text
presentExportWritten lang path document =
    writtenText lang (T.pack path) (documentRows document)
