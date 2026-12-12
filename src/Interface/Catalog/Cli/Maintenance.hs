{-# LANGUAGE TemplateHaskell #-}

{- | 文言：画面を開かないサブコマンド（init・migrate・peer recover・rotate-keys）。
文言の正本は @messages/cli/maintenance/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Maintenance
    ( initMissingOptionsText
    , terminalRequiredConfirmText
    , terminalRequiredInputText
    , createBookFailedText
    , bookCreatedText
    , recoveryWriteDownText
    , recoveryConfirmPromptText
    , recoveryInputPromptText
    , recoveryCodeUnreadableText
    , migrationCheckedText
    , migrationDoneText
    , recoveredVerifiedText
    , keysRotatedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/maintenance"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


initMissingOptionsText :: Language -> Text
initMissingOptionsText lang = initMissingOptions (localeOf lang)


terminalRequiredConfirmText :: Language -> Text
terminalRequiredConfirmText lang = terminalRequiredConfirm (localeOf lang)


terminalRequiredInputText :: Language -> Text
terminalRequiredInputText lang = terminalRequiredInput (localeOf lang)


createBookFailedText :: Language -> Text
createBookFailedText lang = createBookFailed (localeOf lang)


bookCreatedText :: Language -> Text
bookCreatedText lang = bookCreated (localeOf lang)


recoveryWriteDownText :: Language -> Text
recoveryWriteDownText lang = recoveryWriteDown (localeOf lang)


recoveryConfirmPromptText :: Language -> Text
recoveryConfirmPromptText lang = recoveryConfirmPrompt (localeOf lang)


recoveryInputPromptText :: Language -> Text
recoveryInputPromptText lang = recoveryInputPrompt (localeOf lang)


recoveryCodeUnreadableText :: Language -> Text
recoveryCodeUnreadableText lang = recoveryCodeUnreadable (localeOf lang)


migrationCheckedText :: Language -> Int -> Text
migrationCheckedText lang = migrationChecked (localeOf lang)


migrationDoneText :: Language -> Int -> Text
migrationDoneText lang = migrationDone (localeOf lang)


recoveredVerifiedText :: Language -> Int -> Text
recoveredVerifiedText lang = recoveredVerified (localeOf lang)


keysRotatedText :: Language -> Int -> Text
keysRotatedText lang = keysRotated (localeOf lang)
