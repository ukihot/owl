{- | コントローラーの共通部分：画面ごとのキー操作（設計書 11.7、Brick.Keybindings）。

画面ごとに操作の型 @k@（'Bounded'・'Enum'）を一つ持ち、その全ての操作について既定のキーと説明（'ScreenKeys'、
文言は Catalog）を決める。キーの振り分け（'screenDispatcher'）と下部の案内（'keyHints'）は、
どちらもこの一覧から作るので、案内と受け付けるキーは食い違わない。キーの衝突は 'screenDispatcher' が 'Left' で返す。
-}
module Owl.Interface.Controller.Keys
    ( ScreenKeys (..)
    , screenDispatcher
    , keyHints
    , everyAction
    )
where

import Brick.Keybindings
    ( Binding
    , KeyDispatcher
    , KeyHandler
    , bindingsForEvent
    , keyDispatcher
    , keyEvents
    , newKeyConfig
    , onEvent
    )
import Data.Functor.Identity (Identity (..))
import Data.Text (Text)

import Data.Text qualified as T


-- | 画面の操作ごとの既定のキーと説明。
data ScreenKeys k = ScreenKeys
    { keysOf :: k -> [Binding]
    , describeKey :: k -> Text
    }


everyAction :: (Bounded k, Enum k) => [k]
everyAction = [minBound .. maxBound]


-- | 操作ごとに処理 @act@ を割り当てた振り分け。キーが衝突すれば、そのキーと操作を返す。
screenDispatcher
    :: (Bounded k, Enum k, Ord k, Show k)
    => ScreenKeys k -> (k -> m ()) -> Either [(Binding, [KeyHandler k m])] (KeyDispatcher k m)
screenDispatcher keys act =
    keyDispatcher
        ( newKeyConfig
            (keyEvents [(T.show k, k) | k <- everyAction])
            [(k, keysOf keys k) | k <- everyAction]
            []
        )
        [onEvent k (describeKey keys k) (act k) | k <- everyAction]


-- | 下部の案内：操作の順に、振り分けが受け付けるキーと説明。振り分けを作れなければ空。
keyHints :: (Bounded k, Enum k, Ord k, Show k) => ScreenKeys k -> [([Binding], Text)]
keyHints keys = case screenDispatcher keys (const (Identity ())) of
    Left _ -> []
    Right dispatcher ->
        -- 受け付けるキーを、既定のキーとして書いた順に示す
        [ (bs, describeKey keys k)
        | k <- everyAction
        , let
            accepted = bindingsForEvent dispatcher k
            bs = filter (`elem` accepted) (keysOf keys k)
        , not (null bs)
        ]
