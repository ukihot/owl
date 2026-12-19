{- | Discovery Lease の告知の署名・検証とローカル保存（設計書 6.21.5、Phase 12 T12-02）。

告知は hushway の Gossip を不透明なバイト列として通る（hushway は中身を解釈しない）。
受け取った owl はここで、担当端末の署名・現在の Membership・組織と帳簿の範囲・
保存先の存在を検証してから、担当の判定（'Domain.Storage.Discovery.decideDiscovery'）に使う。
検証できない告知は保存もしない。

検証済みの告知は帳簿のローカル状態（@.owl\/state\/discovery-leases.json@）に置く。
同期はしない。期限切れは落とす。壊れたファイルは空として扱い、記帳を止めない
（Lease は性能のための仕組みで、無くても正しさは変わらない）。
-}
module Infrastructure.Storage.Discovery
    ( maxLeaseAnnouncement
    , signLeaseAnnouncement
    , verifyLeaseAnnouncement
    , leaseStorePath
    , loadLeaseAnnouncements
    , recordLeaseAnnouncement
    , pruneLeaseAnnouncements
    )
where

import Control.Exception (IOException, try)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), decodeStrict, encode, object, (.=))
import Data.Aeson.Types (parseJSON, parseMaybe)
import Data.ByteString (ByteString)
import Data.Char (isHexDigit)
import Data.List (nub, sort)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Data.Word (Word64)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Membership
    ( MembershipState
    , memberSigningKey
    , memberSigningKeyBytes
    , membershipEpoch
    , validAt
    )
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Storage.Discovery
    ( DiscoveryLease
    , LeaseScope (..)
    , leaseExpiresAt
    , leaseGeneration
    , leaseHolder
    , leaseIssuedAt
    , leaseMessage
    , leaseScope
    , mkDiscoveryLease
    )
import Domain.Storage.Provider (StorageId)
import Infrastructure.Store.Layout (stateDir, writeDurably)


-- | 告知の上限（hushway の Gossip フレームと IPC の上限と一致させる）。
maxLeaseAnnouncement :: Int
maxLeaseAnnouncement = 1024


-- | 覚えておく告知の上限。
maxStoredAnnouncements :: Int
maxStoredAnnouncements = 256


{- | 自端末の Lease に署名して告知のバイト列にする。

署名鍵の種は鍵置き場から読んだものを渡す。種が不正なら 'Nothing'。
-}
signLeaseAnnouncement :: ByteString -> DiscoveryLease -> Maybe ByteString
signLeaseAnnouncement seed lease = case Ed.secretKey seed of
    CryptoFailed _ -> Nothing
    CryptoPassed secret ->
        let
            signature = BA.convert (Ed.sign secret (Ed.toPublic secret) (leaseMessage lease))
            scope = leaseScope lease
            announcement =
                encode $
                    object
                        [ "v" .= (1 :: Int)
                        , "org" .= uuidText (scopeOrganization scope)
                        , "book" .= uuidText (scopeBook scope)
                        , "storage" .= uuidText (scopeStorage scope)
                        , "holder" .= uuidText (leaseHolder lease)
                        , "generation" .= leaseGeneration lease
                        , "issued" .= iso8601Show (leaseIssuedAt lease)
                        , "expires" .= iso8601Show (leaseExpiresAt lease)
                        , "signature" .= TE.decodeUtf8 (hexEncode signature)
                        ]
        in
            if LBS.length announcement <= fromIntegral maxLeaseAnnouncement
                then Just (LBS.toStrict announcement)
                else Nothing
    where
        uuidText :: Id k -> Text
        uuidText (Id uuid) = T.pack (UUID.toString uuid)


{- | 告知を検証する。組織・帳簿が一致し、保存先が存在し、担当が現在の構成員で、
署名が担当の登録済み公開鍵で確かめられるときだけ Lease を返す。
-}
verifyLeaseAnnouncement
    :: MembershipState
    -> Id 'KOrganization
    -> Id 'KBook
    -> (StorageId -> Bool)
    -> ByteString
    -> Maybe DiscoveryLease
verifyLeaseAnnouncement membership org book storageExists announcement = do
    (lease, signature) <- parseAnnouncement announcement
    let
        scope = leaseScope lease
    if scopeOrganization scope == org
        && scopeBook scope == book
        && storageExists (scopeStorage scope)
        then pure ()
        else Nothing
    member <- validAt (leaseHolder lease) (membershipEpoch membership) membership
    case ( Ed.publicKey (memberSigningKeyBytes (memberSigningKey member))
         , Ed.signature signature
         ) of
        (CryptoPassed public, CryptoPassed proof)
            | Ed.verify public (leaseMessage lease) proof -> Just lease
        _ -> Nothing


-- | 告知を読む。欄の集合・型・長さを厳密に確かめる（未知の欄は拒否する）。
parseAnnouncement :: ByteString -> Maybe (DiscoveryLease, ByteString)
parseAnnouncement announcement
    | BS.length announcement > maxLeaseAnnouncement = Nothing
    | otherwise = do
        Object fields <- decodeStrict announcement
        if sort (KeyMap.keys fields) == expectedKeys then pure () else Nothing
        Number version <- KeyMap.lookup "v" fields
        if version == 1 then pure () else Nothing
        org <- uuidField fields "org"
        book <- uuidField fields "book"
        storage <- uuidField fields "storage"
        holder <- uuidField fields "holder"
        Number generationValue <- KeyMap.lookup "generation" fields
        generation <- parseMaybe parseJSON (Number generationValue) :: Maybe Word64
        issued <- timeField fields "issued"
        expires <- timeField fields "expires"
        String signatureText <- KeyMap.lookup "signature" fields
        signature <- hexBytes 64 signatureText
        lease <-
            mkDiscoveryLease
                (LeaseScope (Id org) (Id book) (Id storage))
                (Id holder)
                generation
                issued
                expires
        pure (lease, signature)
    where
        expectedKeys =
            sort $
                map
                    Key.fromText
                    [ "v"
                    , "org"
                    , "book"
                    , "storage"
                    , "holder"
                    , "generation"
                    , "issued"
                    , "expires"
                    , "signature"
                    ]
        uuidField fields name = do
            String text <- KeyMap.lookup (Key.fromText name) fields
            UUID.fromString (T.unpack text)
        timeField fields name = do
            String text <- KeyMap.lookup (Key.fromText name) fields
            iso8601ParseM (T.unpack text)
        hexBytes expected text
            | T.length text == expected * 2
            , T.all isHexDigit text =
                case hexDecode (TE.encodeUtf8 text) of
                    Just bytes | BS.length bytes == expected -> Just bytes
                    _ -> Nothing
            | otherwise = Nothing


-- | 検証済み告知のローカル保存先（同期しない）。
leaseStorePath :: FilePath -> FilePath
leaseStorePath root = stateDir root </> "discovery-leases.json"


-- | 保存した告知を読む。無い・壊れているときは空。
loadLeaseAnnouncements :: FilePath -> IO [ByteString]
loadLeaseAnnouncements root = do
    let
        path = leaseStorePath root
    exists <- doesFileExist path
    if not exists
        then pure []
        else do
            read' <- try (BS.readFile path) :: IO (Either IOException ByteString)
            pure $ case read' of
                Left _ -> []
                Right bytes -> maybe [] id (decodeStored bytes)
    where
        decodeStored bytes = do
            Array items <- decodeStrict bytes
            traverse hexItem (foldr (:) [] items)
        hexItem (String text)
            | T.all isHexDigit text
            , even (T.length text) =
                case hexDecode (TE.encodeUtf8 text) of
                    Just bytes | BS.length bytes <= maxLeaseAnnouncement -> Just bytes
                    _ -> Nothing
        hexItem _ = Nothing


{- | 検証済みの告知を保存し、期限切れ・重複を落として残りを返す。

呼び出し側は 'verifyLeaseAnnouncement' を通った告知だけを渡すこと。
ここでは期限の判定のために告知を読むが、署名は確かめ直さない。
-}
recordLeaseAnnouncement :: FilePath -> UTCTime -> ByteString -> IO [ByteString]
recordLeaseAnnouncement root now announcement = do
    stored <- loadLeaseAnnouncements root
    let
        kept = pruneLeaseAnnouncements now (stored <> [announcement])
    writeDurably
        root
        True
        (leaseStorePath root)
        ( encode
            (map (TE.decodeUtf8 . hexEncode) kept)
        )
    pure kept


-- | 期限切れ・読めない・重複した告知を落とし、上限までに絞る。
pruneLeaseAnnouncements :: UTCTime -> [ByteString] -> [ByteString]
pruneLeaseAnnouncements now announcements =
    takeLast maxStoredAnnouncements (nub (filter alive announcements))
    where
        alive announcement = case parseAnnouncement announcement of
            Just (lease, _) -> leaseExpiresAt lease > now
            Nothing -> False
        takeLast n xs = drop (length xs - n) xs


-- | 16 進表記（署名と保存形式に使う）。
hexEncode :: ByteString -> ByteString
hexEncode = BS.concatMap pair
    where
        pair byte =
            BS.pack
                [ digit (byte `div` 16)
                , digit (byte `mod` 16)
                ]
        digit n
            | n < 10 = 48 + n
            | otherwise = 87 + n


hexDecode :: ByteString -> Maybe ByteString
hexDecode bytes
    | odd (BS.length bytes) = Nothing
    | otherwise = BS.pack <$> go (BS.unpack bytes)
    where
        go [] = Just []
        go (a : b : rest) = do
            hi <- value a
            lo <- value b
            (hi * 16 + lo :) <$> go rest
        go _ = Nothing
        value c
            | 48 <= c && c <= 57 = Just (c - 48)
            | 97 <= c && c <= 102 = Just (c - 87)
            | 65 <= c && c <= 70 = Just (c - 55)
            | otherwise = Nothing
