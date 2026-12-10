{- | Relying-party identifiers that need no domain.

A local authentication realm is named
@\<application\>.\<uuid\>.hasskey.invalid@. @.invalid@ is reserved
(RFC 2606, RFC 6761 §6.4) and never resolves, so nobody can own it: no DNS
entry, web server, central registry or hasskey service is involved.

The UUID is created once, when the realm is initialized, and then persisted.
Every machine that serves the same realm must use the same UUID (copy the
realm file or pass its RP ID to 'parseRealmRPId'); never regenerate it per
run or per PC, or existing passkeys stop matching.

The UUID makes the RP ID unique; it does not authenticate the application.
Any local program that knows the RP ID can ask a phone for an assertion
under it (the user still has to approve on the phone).
-}
module Hasskey.Realm
    ( LocalRealm
    , RealmError (..)
    , RPId
    , rpIdText
    , realmApplication
    , realmUUID
    , realmRPId
    , hasskeyTestRPId
    , thirdPartyRPId
    , mkLocalRealm
    , parseRealmRPId
    , newLocalRealm
    , loadOrCreateRealm
    )
where

import Control.Exception (IOException, try)
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.Text (Text)
import Data.Word (Word8)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE


-- | A WebAuthn relying-party identifier.
newtype RPId = RPId Text
    deriving stock (Eq, Ord, Show)


-- | The RP ID as sent to the authenticator.
rpIdText :: RPId -> Text
rpIdText (RPId text) = text


-- | A named, persistent local authentication realm.
data LocalRealm = LocalRealm
    { realmApplication :: !Text
    -- ^ One lower-case DNS label.
    , realmUUID :: !Text
    -- ^ Canonical lower-case UUID, fixed when the realm was created.
    }
    deriving stock (Eq, Show)


-- | Why a realm could not be made, read or stored.
data RealmError
    = InvalidApplicationName Text
    | InvalidRealmUUID Text
    | InvalidRealmRPId Text
    | RealmApplicationMismatch Text Text
    | RealmFileUnreadable FilePath String
    deriving stock (Eq, Show)


realmSuffix :: Text
realmSuffix = ".hasskey.invalid"


-- | @\<application\>.\<uuid\>.hasskey.invalid@
realmRPId :: LocalRealm -> RPId
realmRPId LocalRealm {realmApplication, realmUUID} =
    RPId (realmApplication <> "." <> realmUUID <> realmSuffix)


-- | The fixed test identifier (RFC 2606 reserves @.test@).
hasskeyTestRPId :: RPId
hasskeyTestRPId = RPId "hasskey.test"


{- | An RP ID owned by someone else. Never the default: use it only for a
service whose credentials the caller is entitled to use.
-}
thirdPartyRPId :: Text -> RPId
thirdPartyRPId = RPId


{- | Validate an application name (one lower-case DNS label) and a UUID in
canonical lower-case form.
-}
mkLocalRealm :: Text -> Text -> Either RealmError LocalRealm
mkLocalRealm application uuid
    | not (isLabel application) = Left (InvalidApplicationName application)
    | not (isUUID uuid) = Left (InvalidRealmUUID uuid)
    | otherwise = Right (LocalRealm application uuid)


-- | Recover a realm from its RP ID, e.g. to set up a second machine.
parseRealmRPId :: Text -> Either RealmError LocalRealm
parseRealmRPId rpId = case T.stripSuffix realmSuffix rpId of
    Just rest
        | (application, dotUUID) <- T.breakOn "." rest
        , Just uuid <- T.stripPrefix "." dotUUID ->
            mkLocalRealm application uuid
    _ -> Left (InvalidRealmRPId rpId)


-- | A realm with a fresh random (version 4) UUID.
newLocalRealm :: Text -> IO (Either RealmError LocalRealm)
newLocalRealm application = do
    bytes <- BS.unpack <$> getRandomBytes 16
    pure (mkLocalRealm application (formatUUID bytes))


{- | Read the realm stored at the path, or create and store a new one if the
file does not exist. A stored realm for another application is an error, and
an unreadable file is never silently replaced.
-}
loadOrCreateRealm :: FilePath -> Text -> IO (Either RealmError LocalRealm)
loadOrCreateRealm path application = do
    exists <- doesFileExist path
    if exists
        then
            try (BS.readFile path) >>= \case
                Left (e :: IOException) -> pure (Left (RealmFileUnreadable path (show e)))
                Right bytes -> pure $ do
                    stored <-
                        either
                            (const (Left (InvalidRealmRPId (T.pack path))))
                            (parseRealmRPId . T.strip)
                            (TE.decodeUtf8' bytes :: Either TE.UnicodeException Text)
                    if realmApplication stored == application
                        then Right stored
                        else Left (RealmApplicationMismatch application (realmApplication stored))
        else
            newLocalRealm application >>= \case
                Left failure -> pure (Left failure)
                Right realm -> do
                    written <-
                        try $ do
                            createDirectoryIfMissing True (takeDirectory path)
                            BS.writeFile path (TE.encodeUtf8 (rpIdText (realmRPId realm) <> "\n"))
                    pure $ case written of
                        Left (e :: IOException) -> Left (RealmFileUnreadable path (show e))
                        Right () -> Right realm


isLabel :: Text -> Bool
isLabel label =
    T.length label >= 1
        && T.length label <= 63
        && T.all (\c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-') label
        && not (T.isPrefixOf "-" label)
        && not (T.isSuffixOf "-" label)


isUUID :: Text -> Bool
isUUID uuid =
    T.length uuid == 36
        && and (zipWith valid [0 :: Int ..] (T.unpack uuid))
    where
        valid index c
            | index `elem` [8, 13, 18, 23] = c == '-'
            | otherwise = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')


formatUUID :: [Word8] -> Text
formatUUID bytes =
    let
        versioned = zipWith fix [0 :: Int ..] bytes
        fix 6 b = (b .&. 0x0f) .|. 0x40
        fix 8 b = (b .&. 0x3f) .|. 0x80
        fix _ b = b
        hex = concatMap (\b -> [digit (b `shiftR` 4), digit (b .&. 15)]) versioned
        digit n = BC.index "0123456789abcdef" (fromIntegral n)
        (a, r1) = splitAt 8 hex
        (b', r2) = splitAt 4 r1
        (c, r3) = splitAt 4 r2
        (d, e) = splitAt 4 r3
    in
        T.pack (a <> "-" <> b' <> "-" <> c <> "-" <> d <> "-" <> e)
