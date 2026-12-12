module Main (main) where

import Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.List (isPrefixOf)
import System.Directory
    ( XdgDirectory (XdgData)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    )
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hClose, openBinaryFile)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Hasskey
    ( Options (..)
    , Progress (..)
    , RPId
    , StoredCredential (..)
    , User (..)
    , authenticate
    , defaultOptions
    , es256KeyBytes
    , es256KeyFromBytes
    , hasskeyTestRPId
    , loadOrCreateRealm
    , realmRPId
    , register
    , rpIdText
    , verifiedSignCount
    )


{- | @hasskey-demo register [--rp=test]@ creates a passkey on a phone and
keeps its public key; @hasskey-demo authenticate [--rp=test]@ verifies an
assertion with it.

The default RP ID is this machine's realm
@hasskey-demo.\<uuid\>.hasskey.invalid@ (created once, then reused);
@--rp=test@ uses @hasskey.test@. The realm and the public keys live under
the XDG data directory @hasskey-demo@; nothing secret is stored or printed.
-}
main :: IO ()
main = do
    arguments <- getArgs
    rpId <- chooseRP arguments
    case filter (not . isOption) arguments of
        ["register"] -> registerDemo rpId
        ["authenticate"] -> authenticateDemo rpId
        _ -> die "usage: hasskey-demo (register | authenticate) [--rp=test]"
    where
        isOption = ("--" `isPrefixOf`)


registerDemo :: RPId -> IO ()
registerDemo rpId = do
    path <- credentialPath rpId
    -- Never overwrite a stored credential: refuse before the ceremony, so
    -- no passkey is created only to be discarded, and check again before
    -- writing in case the file appeared meanwhile.
    refuseOverwrite path
    putStrLn ("Registering a passkey for RP ID " <> T.unpack (rpIdText rpId))
    userId <- getRandomBytes 16
    result <- register options rpId "Hasskey demo" (User userId "hasskey-demo" "Hasskey demo user")
    credential <- either (die . ("Registration failed: " <>) . show) pure result
    refuseOverwrite path
    BS.writeFile path (encodeCredential credential)
    putStrLn
        ("Registered credential " <> shortHex (storedCredentialId credential) <> "; public key in " <> path)


authenticateDemo :: RPId -> IO ()
authenticateDemo rpId = do
    path <- credentialPath rpId
    exists <- doesFileExist path
    stored <-
        if exists
            then decodeCredential rpId <$> readBounded path maxCredentialFileBytes
            else pure Nothing
    credential <-
        maybe (die ("No usable credential for this RP ID; run register first (" <> path <> ")")) pure stored
    putStrLn ("Authenticating with RP ID " <> T.unpack (rpIdText rpId))
    result <- authenticate options rpId [credential]
    verified <- either (die . ("Authentication failed: " <>) . show) pure result
    putStrLn
        ( "Verified: ES256 signature, RP ID, user presence and verification (sign count "
            <> show (verifiedSignCount verified)
            <> ")."
        )


options :: Options
options = defaultOptions {optionProgress = putStrLn . describe}
    where
        describe = \case
            WaitingForPhone -> "Scan with the phone and keep Bluetooth on."
            PhoneNearby -> "Phone is nearby. Opening the encrypted channel."
            ChannelEstablished -> "Encrypted channel established. Confirm on the phone."


chooseRP :: [String] -> IO RPId
chooseRP arguments
    | "--rp=test" `elem` arguments = pure hasskeyTestRPId
    | otherwise = do
        directory <- demoDirectory
        either (die . ("Realm unavailable: " <>) . show) (pure . realmRPId)
            =<< loadOrCreateRealm (directory </> "realm") "hasskey-demo"


demoDirectory :: IO FilePath
demoDirectory = do
    directory <- getXdgDirectory XdgData "hasskey-demo"
    createDirectoryIfMissing True directory
    pure directory


credentialPath :: RPId -> IO FilePath
credentialPath rpId = (</> ("credential-" <> T.unpack (rpIdText rpId))) <$> demoDirectory


{- | Four lines: RP ID, credential ID (hex), public key X || Y (hex), user
handle (hex, or @-@ when unknown). The three-line form written before the
user handle was recorded is still read, with the handle unknown.
-}
encodeCredential :: StoredCredential -> ByteString
encodeCredential credential =
    BC.unlines
        [ TE.encodeUtf8 (rpIdText (storedRPId credential))
        , convertToBase Base16 (storedCredentialId credential)
        , convertToBase Base16 (es256KeyBytes (storedKey credential))
        , maybe "-" (convertToBase Base16) (storedUserId credential)
        ]


decodeCredential :: RPId -> ByteString -> Maybe StoredCredential
decodeCredential rpId bytes = case BC.lines bytes of
    [storedRP, credentialHex, keyHex] -> build storedRP credentialHex keyHex Nothing
    [storedRP, credentialHex, keyHex, "-"] -> build storedRP credentialHex keyHex Nothing
    [storedRP, credentialHex, keyHex, userHex]
        | Right userId <- convertFromBase Base16 userHex ->
            build storedRP credentialHex keyHex (Just userId)
    _ -> Nothing
    where
        build storedRP credentialHex keyHex userId
            | TE.decodeUtf8Lenient storedRP == rpIdText rpId
            , Right credentialId <- convertFromBase Base16 credentialHex
            , Right keyBytes <- convertFromBase Base16 keyHex =
                (\key -> StoredCredential rpId credentialId key userId)
                    <$> es256KeyFromBytes keyBytes
            | otherwise = Nothing


{- | A credential file is four short lines (RP ID, hex credential ID of at
most 1023 bytes, hex public key); 8 KiB is generous. Reading is capped so
a replaced file cannot make the demo allocate without bound.
-}
maxCredentialFileBytes :: Int
maxCredentialFileBytes = 8192


refuseOverwrite :: FilePath -> IO ()
refuseOverwrite path = do
    exists <- doesFileExist path
    if exists
        then
            die
                ( "A credential is already stored at "
                    <> path
                    <> "; refusing to overwrite it. Move it away first if you "
                    <> "really want to register a new passkey."
                )
        else pure ()


{- | Read at most @limit + 1@ bytes, so an oversized file is detectable
(and then fails to decode) without reading it whole.
-}
readBounded :: FilePath -> Int -> IO ByteString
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
    bytes <- loop (limit + 1) []
    hClose handle
    pure (if BS.length bytes > limit then BS.empty else bytes)


shortHex :: ByteString -> String
shortHex = BC.unpack . convertToBase Base16 . BS.take 4
