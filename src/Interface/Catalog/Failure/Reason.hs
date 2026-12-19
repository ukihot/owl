{-# LANGUAGE TemplateHaskell #-}

{- | 文言：保存・復元の失敗の理由（'StoreReason'）。基盤層は種類だけを返し、
文言化はここで行う。文言の正本は @messages/failure/reason/@ の JSON 定義。
外部（OS・解析器）の詳細はそのまま示す。
-}
module Interface.Catalog.Failure.Reason
    ( storeReasonText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Infrastructure.OpenBook (StoreReason (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/reason"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


storeReasonText :: Language -> StoreReason -> Text
storeReasonText lang = \case
    KeyStoreUnavailableReason -> keyStoreUnavailable loc
    RecoveryCodeNotConfirmed -> recoveryCodeNotConfirmed loc
    DivergedKeyRotationRefused -> divergedKeyRotationRefused loc
    MigrationDestinationExists -> migrationDestinationExists loc
    MigrationEvidenceUnsupported -> migrationEvidenceUnsupported loc
    MigrationSourceCheckFailed -> migrationSourceCheckFailed loc
    MigrationTrialMismatch -> migrationTrialMismatch loc
    MigrationNoTransactions -> migrationNoTransactions loc
    MigrationMismatch -> migrationMismatch loc
    MigrationParentMissing -> migrationParentMissing loc
    MigrationTxMissing -> migrationTxMissing loc
    MigrationSymlinkFound -> migrationSymlinkFound loc
    MigrationNonTxObject -> migrationNonTxObject loc
    RepositoryMismatch -> repositoryMismatch loc
    InvalidKeyMaterial -> invalidKeyMaterial loc
    DecryptionFailed -> decryptionFailed loc
    SignatureMismatch -> signatureMismatch loc
    KeyNotRegistered -> keyNotRegistered loc
    RecoveryPackageInvalid -> recoveryPackageInvalid loc
    RecoveryPackageSignatureInvalid -> recoveryPackageSignatureInvalid loc
    DifferentKeyRegistered -> differentKeyRegistered loc
    NewPeerIdRequired -> newPeerIdRequired loc
    RootKeyMismatch -> rootKeyMismatch loc
    DataKeyMismatch -> dataKeyMismatch loc
    RecoveryWordListMissing places -> recoveryWordListMissing loc (T.pack places)
    RecoveryWordListInvalid -> recoveryWordListInvalid loc
    RecoveryCodeMalformed -> recoveryCodeMalformed loc
    BackupManifestMissing -> backupManifestMissing loc
    BackupSealedInvalid -> backupSealedInvalid loc
    BackupCatalogSignatureMismatch -> backupCatalogSignatureMismatch loc
    StoredObjectInvalid -> storedObjectInvalid loc
    ExternalReason detail -> external loc (T.pack detail)
    where
        loc = localeOf lang
