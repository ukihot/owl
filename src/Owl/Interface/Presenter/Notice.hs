-- | プレゼンターの共通部分：操作の結果として画面に出す知らせ。
module Owl.Interface.Presenter.Notice
    ( Tone (..)
    , Notice (..)
    )
where

import Data.Text (Text)


data Tone = Succeeded | Failed
    deriving stock (Eq, Show)


data Notice = Notice
    { noticeTone :: Tone
    , noticeLines :: [Text]
    }
    deriving stock (Eq, Show)
