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
    , hasskeyTestRPId
    , loadOrCreateRealm
    , realmRPId
    , register
    , rpIdText
    , verifiedSignCount
    )
import Hasskey.CTAP (es256KeyBytes, es256KeyFromBytes)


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
    putStrLn ("Registering a passkey for RP ID " <> T.unpack (rpIdText rpId))
    userId <- getRandomBytes 16
    result <- register options rpId "Hasskey demo" (User userId "hasskey-demo" "Hasskey demo user")
    credential <- either (die . ("Registration failed: " <>) . show) pure result
    path <- credentialPath rpId
    BS.writeFile path (encodeCredential credential)
    putStrLn
        ("Registered credential " <> shortHex (storedCredentialId credential) <> "; public key in " <> path)


authenticateDemo :: RPId -> IO ()
authenticateDemo rpId = do
    path <- credentialPath rpId
    exists <- doesFileExist path
    stored <- if exists then decodeCredential rpId <$> BS.readFile path else pure Nothing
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


-- | Three lines: RP ID, credential ID (hex), public key X || Y (hex).
encodeCredential :: StoredCredential -> ByteString
encodeCredential credential =
    BC.unlines
        [ TE.encodeUtf8 (rpIdText (storedRPId credential))
        , convertToBase Base16 (storedCredentialId credential)
        , convertToBase Base16 (es256KeyBytes (storedKey credential))
        ]


decodeCredential :: RPId -> ByteString -> Maybe StoredCredential
decodeCredential rpId bytes = case BC.lines bytes of
    [storedRP, credentialHex, keyHex]
        | TE.decodeUtf8Lenient storedRP == rpIdText rpId
        , Right credentialId <- convertFromBase Base16 credentialHex
        , Right keyBytes <- convertFromBase Base16 keyHex ->
            StoredCredential rpId credentialId <$> es256KeyFromBytes keyBytes
    _ -> Nothing


shortHex :: ByteString -> String
shortHex = BC.unpack . convertToBase Base16 . BS.take 4
