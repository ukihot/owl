{-# LANGUAGE CPP #-}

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

import Control.Exception (IOException, finally, try)
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (toLower)
import Data.Text (Text)
import Data.Word (Word8)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath (takeDirectory)
import System.IO (IOMode (ReadMode), hClose, openBinaryFile)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE


#if defined(mingw32_HOST_OS)
import System.Win32.File qualified as Win32
#else
import System.Posix.Files qualified as Posix
#endif


-- | A WebAuthn relying-party identifier.
newtype RPId = RPId Text
    deriving stock (Eq, Ord, Show)


-- | The RP ID as sent to the authenticator.
rpIdText :: RPId -> Text
rpIdText (RPId text) = text


-- | A named, persistent local authentication realm.
data LocalRealm = LocalRealm {
    -- One lower-case DNS label.
    realmApplication :: !Text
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
    | {- | The realm file is longer than 4 KiB; the fields are its path and
      the length read (capped at 4097, so a huge file reports 4097).
      -}
      RealmFileTooLarge FilePath Int
    | -- | Not a valid third-party RP ID (see 'thirdPartyRPId').
      InvalidThirdPartyRPId Text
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

The text must be a domain name: dot-separated labels of 1..63 characters
from @a-z@, @A-Z@, @0-9@ and @-@ (not starting or ending with @-@), at most
253 characters in total, with a final label that is not all digits (so an
IP address is refused). Internationalized names must be given in punycode
(@xn--…@). Whitespace, quotes, backslashes, control characters and other
punctuation are refused, as are @hasskey.invalid@, anything under it and
@hasskey.test@: those names belong to local realms and tests, and a
third-party RP ID must not impersonate them. The text is kept as given
(case included), because the RP ID hash is over the exact string; lower
case is recommended.
-}
thirdPartyRPId :: Text -> Either RealmError RPId
thirdPartyRPId text
    | isThirdPartyRPId text = Right (RPId text)
    | otherwise = Left (InvalidThirdPartyRPId text)


isThirdPartyRPId :: Text -> Bool
isThirdPartyRPId text =
    T.length text >= 1
        && T.length text <= 253
        && all isDomainLabel labels
        && not (allDigits (lastLabel labels))
        && lowered /= "hasskey.invalid"
        && not (T.isSuffixOf ".hasskey.invalid" lowered)
        && lowered /= "hasskey.test"
    where
        labels = T.splitOn "." text
        lowered = T.map toLower text
        lastLabel [] = ""
        lastLabel [label] = label
        lastLabel (_ : rest) = lastLabel rest
        allDigits label =
            not (T.null label) && T.all (\c -> c >= '0' && c <= '9') label


-- | One DNS label, either case: 1..63 of @a-z A-Z 0-9 -@, no edge hyphens.
isDomainLabel :: Text -> Bool
isDomainLabel label =
    T.length label >= 1
        && T.length label <= 63
        && T.all isLabelChar label
        && not (T.isPrefixOf "-" label)
        && not (T.isSuffixOf "-" label)
    where
        isLabelChar c =
            (c >= 'a' && c <= 'z')
                || (c >= 'A' && c <= 'Z')
                || (c >= '0' && c <= '9')
                || c == '-'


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
an existing file, readable or not, is never replaced.

Reading an existing file is capped at 4 KiB ('RealmFileTooLarge');
symlinks are followed and permissions are not checked, so keep the file
in a trusted directory.

Creation is safe against concurrent initializers and crashes: the RP ID is
written in full to a uniquely named temporary file next to the target, then
published under the target name by an operation that fails if the target
exists (@link(2)@, or @MoveFileEx@ without @MOVEFILE_REPLACE_EXISTING@).
The target therefore appears whole or not at all; exactly one initializer
wins, and every other one reads the winner's realm. A process killed while
writing leaves only its temporary file, which is never read.
-}
loadOrCreateRealm :: FilePath -> Text -> IO (Either RealmError LocalRealm)
loadOrCreateRealm path application = do
    exists <- doesFileExist path
    if exists then readRealm else create
    where
        readRealm =
            try (readBounded path (maxRealmFileBytes + 1)) >>= \case
                Left (e :: IOException) -> pure (Left (RealmFileUnreadable path (show e)))
                Right bytes
                    | BS.length bytes > maxRealmFileBytes ->
                        pure (Left (RealmFileTooLarge path (BS.length bytes)))
                    | otherwise -> pure $ do
                        stored <-
                            either
                                (const (Left (InvalidRealmRPId (T.pack path))))
                                (parseRealmRPId . T.strip)
                                (TE.decodeUtf8' bytes :: Either TE.UnicodeException Text)
                        if realmApplication stored == application
                            then Right stored
                            else
                                Left
                                    (RealmApplicationMismatch application (realmApplication stored))
        create =
            newLocalRealm application >>= \case
                Left failure -> pure (Left failure)
                Right realm -> do
                    suffix <- T.unpack . formatHex . BS.unpack <$> getRandomBytes 8
                    let
                        temporary = path <> "." <> suffix <> ".tmp"
                    published <-
                        try
                            ( do
                                createDirectoryIfMissing True (takeDirectory path)
                                BS.writeFile temporary (TE.encodeUtf8 (rpIdText (realmRPId realm) <> "\n"))
                                publishNew temporary path
                            )
                            `finally` (try (removeFile temporary) :: IO (Either IOException ()))
                    case published of
                        Right () -> pure (Right realm)
                        Left (e :: IOException) -> do
                            -- Lost the race (or the target appeared meanwhile): use the winner's.
                            appeared <- doesFileExist path
                            if appeared then readRealm else pure (Left (RealmFileUnreadable path (show e)))


{- | A realm file holds one RP ID and a newline (well under 200 bytes);
4 KiB is generous. Reading is capped so a replaced or hostile file cannot
make this process allocate without bound. Note the file is still followed
through symlinks and its permissions are not checked.
-}
maxRealmFileBytes :: Int
maxRealmFileBytes = 4096


-- | Read at most @limit@ bytes of a file.
readBounded :: FilePath -> Int -> IO BS.ByteString
readBounded path limit = do
    handle <- openBinaryFile path ReadMode
    let
        loop remaining chunks
            | remaining <= 0 = pure (BS.concat (reverse chunks))
            | otherwise = do
                chunk <- BS.hGetSome handle remaining
                if BS.null chunk
                    then pure (BS.concat (reverse chunks))
                    else loop (remaining - BS.length chunk) (chunk : chunks)
    loop limit [] `finally` hClose handle


{- | Give the complete file @from@ the name @to@, failing if @to@ exists.
On POSIX @from@ stays and the caller removes it.
-}
publishNew :: FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
-- 0x8 = MOVEFILE_WRITE_THROUGH; no MOVEFILE_REPLACE_EXISTING, so an existing target fails.
publishNew from to = Win32.moveFileEx from (Just to) 0x8
#else
publishNew = Posix.createLink
#endif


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


formatHex :: [Word8] -> Text
formatHex = T.pack . concatMap (\b -> [digit (b `shiftR` 4), digit (b .&. 15)])
    where
        digit n = BC.index "0123456789abcdef" (fromIntegral n)


formatUUID :: [Word8] -> Text
formatUUID bytes =
    let
        versioned = zipWith fix [0 :: Int ..] bytes
        fix 6 b = (b .&. 0x0f) .|. 0x40
        fix 8 b = (b .&. 0x3f) .|. 0x80
        fix _ b = b
        hex = T.unpack (formatHex versioned)
        (a, r1) = splitAt 8 hex
        (b', r2) = splitAt 4 r1
        (c, r3) = splitAt 4 r2
        (d, e) = splitAt 4 r3
    in
        T.pack (a <> "-" <> b' <> "-" <> c <> "-" <> d <> "-" <> e)
