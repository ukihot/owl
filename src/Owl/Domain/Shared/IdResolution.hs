{- | 短縮 ID の解決（設計書 5.2）。候補が一意に定まらない参照は拒否する。
誤った仕訳や証憑を参照しないことを最優先とする（FR-TRC-001, UX-015）。
-}
module Owl.Domain.Shared.IdResolution
    ( ResolutionResult (..)
    , resolveId
    , displayIdAmong
    )
where

import Data.Char (isAsciiUpper, isHexDigit)
import Data.Data (Data)
import Data.List (nub, sort)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Id


data ResolutionResult k
    = Resolved (Id k)
    | Ambiguous [Id k]
    | NotFound
    | TooShort
    | WrongKind Text
    | Malformed
    deriving stock (Data, Eq, Generic, Show)


-- | 受け付ける形：正式な UUID、@接頭辞-末尾桁@、末尾 6 桁以上の 16 進数。
resolveId :: forall k. HasPrefix k => Text -> [Id k] -> ResolutionResult k
resolveId input known = case UUID.fromText (T.toLower input) of
    Just u -> if Id u `elem` known then Resolved (Id u) else NotFound
    Nothing -> case T.breakOn "-" input of
        (p, rest)
            | not (T.null rest) ->
                if T.all isAsciiUpper p && not (T.null p)
                    then if p == prefix (Proxy @k) then bySuffix (T.drop 1 rest) else WrongKind p
                    else Malformed
        _ -> bySuffix input
    where
        bySuffix s0
            | T.null s || not (T.all isHexDigit s) = Malformed
            | T.length s < 6 = TooShort
            | otherwise = case sort (nub [i | i <- known, s `T.isSuffixOf` hex i]) of
                [] -> NotFound
                [i] -> Resolved i
                is -> Ambiguous is
            where
                s = T.toLower s0


-- | 末尾 8 桁で表示し、他の識別子と衝突する場合に限り一意になるまで桁を増やす。
displayIdAmong :: forall k. HasPrefix k => [Id k] -> Id k -> Text
displayIdAmong known i = prefix (Proxy @k) <> "-" <> T.takeEnd n h
    where
        h = hex i
        others = [hex j | j <- known, j /= i]
        n = case [k | k <- [8 .. T.length h], all (not . (T.takeEnd k h `T.isSuffixOf`)) others] of
            k : _ -> k
            [] -> T.length h


hex :: Id k -> Text
hex (Id u) = T.filter (/= '-') (UUID.toText u)
