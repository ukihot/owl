-- | 同梱する規則のデータ（@rules/jp@）。法令の境界日はテストのコードに書かず、ここから読む（設計書 13.3）。
module Support.Rules
    ( bundledRules
    , bundledRule
    , firstDay
    , lastDay
    , dayBefore
    , dayAfter
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)

import Data.Text qualified as T

import Owl.Domain.LegalRule
import Owl.Infrastructure.RuleData (loadRuleSet)


bundledRules :: IO RuleSet
bundledRules = loadRuleSet "rules/jp" >>= either (fail . ("bundled rules: " <>) . show) pure


-- | 規則 ID と版で同梱の規則を引く（なければテスト失敗）。
bundledRule :: Text -> Int -> IO LegalRule
bundledRule i n = do
    set <- bundledRules
    case [r | r <- ruleSetRules set, ruleIdText (ruleId r) == i, ruleVersionNumber (ruleVersion r) == n] of
        [r] -> pure r
        _ -> fail ("bundled rule not found: " <> T.unpack i <> "@" <> show n)


-- | 適用の初日。
firstDay :: LegalRule -> Day
firstDay = appliesFrom . effective


-- | 適用の最終日（なければテスト失敗）。
lastDay :: LegalRule -> IO Day
lastDay r =
    maybe (fail ("no last day: " <> T.unpack (ruleIdText (ruleId r)))) pure (appliesUntil (effective r))


dayBefore :: Day -> Day
dayBefore = addDays (-1)


dayAfter :: Day -> Day
dayAfter = addDays 1
