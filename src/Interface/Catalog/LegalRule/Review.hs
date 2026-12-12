{-# LANGUAGE TemplateHaskell #-}

{- | 文言：法令に基づく判定の根拠となった規則（設計書 6.19.3、FR-RUL-006）。
文言の正本は @messages/legal-rule/review/@ の JSON 定義。
-}
module Interface.Catalog.LegalRule.Review
    ( ruleRefText
    , sourceText
    , checkText
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.LegalRule
    ( ReviewStatus (..)
    , RuleId
    , RuleVersion
    , Source (..)
    , ruleIdText
    , ruleVersionNumber
    )
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/legal-rule/review"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 判定に使った規則と版。
ruleRefText :: Language -> RuleId -> RuleVersion -> Text
ruleRefText lang i v = ruleRef (localeOf lang) (ruleIdText i) (ruleVersionNumber v)


-- | 出典：発行機関・資料名・該当条項。
sourceText :: Language -> Source -> Text
sourceText lang s = source (localeOf lang) (authority s) (provision s) (title s)


-- | 一次資料の確認（下書きは要確認）。確認日は分かるときだけ添える。
checkText :: Language -> ReviewStatus -> Maybe Day -> Text
checkText lang = \cases
    Draft _ -> checkDraft locale
    PrimarySourceChecked Nothing -> checkChecked locale
    PrimarySourceChecked (Just on) -> checkCheckedOn locale (T.show on)
    where
        locale = localeOf lang
