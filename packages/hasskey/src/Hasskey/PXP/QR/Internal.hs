module Hasskey.PXP.QR.Internal
    ( QRChannel (..)
    , QRFlow (..)
    , QRSession (..)
    , QRTransportPolicy (..)
    , qrSessionAllowsChannel
    )
where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Crypto.PubKey.ECC.ECDSA qualified as ECDSA


-- | PXP assigns 0 to WebSockets and 1 to Bluetooth Low Energy.
data QRChannel
    = WebSocketChannel
    | BLEChannel
    deriving stock (Eq, Ord, Show)


-- | PXP flow hints for the two CTAP FIDO2 request types.
data QRFlow
    = MakeCredential
    | GetAssertion
    deriving stock (Eq, Ord, Show)


-- | Network fallback policy derived from the QR-advertised channels.
data QRTransportPolicy
    = LocalOnly
    | NetworkAllowed
    deriving stock (Eq, Show)


-- | Ephemeral state required by the internal PXP transport implementation.
data QRSession = QRSession
    { qrSessionUri :: !Text
    -- ^ FIDO URI containing the session secret; do not log or persist it.
    , qrSessionSecret :: !ByteString
    , qrSessionPrivateKey :: !ECDSA.PrivateKey
    , qrSessionFlow :: !QRFlow
    , qrSessionChannels :: !(NonEmpty QRChannel)
    , qrSessionTransportPolicy :: !QRTransportPolicy
    }


-- | Check both the advertised channel set and the local-only policy.
qrSessionAllowsChannel :: QRSession -> QRChannel -> Bool
qrSessionAllowsChannel session channel =
    channel `elem` qrSessionChannels session
        && case qrSessionTransportPolicy session of
            LocalOnly -> channel == BLEChannel
            NetworkAllowed -> True
