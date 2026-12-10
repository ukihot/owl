-- | 文言：画面の最上行（今いる画面までの道筋と owl の版）。記号は言語によらない。
module Owl.Interface.Catalog.Header
    ( crumbSeparator
    , versionLabel
    )
where

import Data.Text (Text)


-- | 道筋の区切り。
crumbSeparator :: Text
crumbSeparator = " › "


-- | 版の表示。
versionLabel :: Text -> Text
versionLabel v = "VERSION " <> v
