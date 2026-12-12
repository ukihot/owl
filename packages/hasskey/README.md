# hasskey

**Phone passkeys for native Haskell programs — no browser, no web server, no domain.**

![version](https://img.shields.io/badge/version-1.0.0-blue)
![GHC](https://img.shields.io/badge/GHC-9.14-5e5086)
![license](https://img.shields.io/badge/license-Apache--2.0-green)

hasskey lets a command-line program register and verify passkeys stored on the user's phone. The program shows a QR code in the terminal. The user scans it with the stock camera and confirms with Face ID, a fingerprint or a PIN. The program then verifies the signed result itself.

## Features

- **Works with the passkeys people already have.** iCloud Keychain and Google Password Manager, through the standard FIDO hybrid flow (PXP). No companion app.
- **No infrastructure to run.** No authentication server, no local web server, no domain to buy. RP IDs like `myapp.<uuid>.hasskey.invalid` are unique without DNS.
- **Verified in Haskell.** RP ID hash, user presence, user verification, credential ID and the ES256 signature are checked by the library. A success value cannot be built without passing them. (One exception to know: `unauthenticatedUserId` is the user handle the phone claimed, which is not covered by the signature — never use it to decide who signed in.)
- **End-to-end encrypted.** BLE proximity check (relayable, like all BLE proximity), then `Noise_KNpsk0_P256_AESGCM_SHA256` over the standard tunnel service, which only relays ciphertext.
- **Fails closed.** Every failure is a typed error; nothing is skipped on timeouts, network errors or odd responses. Inputs are size-bounded at every layer, ceremony inputs are validated before the QR code is shown, and every tunnel step has a deadline.
- **Protocol logic in Haskell.** Native code is limited to reading BLE advertisements from the OS. Cryptography comes from `crypton`.

## Quick start

```haskell
import Hasskey

main :: IO ()
main = do
    realm <- either (fail . show) pure =<< loadOrCreateRealm "realm" "myapp"
    let rp = realmRPId realm

    -- Once per device: create a passkey and keep its public part.
    Right credential <- register defaultOptions rp "My App" User
        { userId = "…random 16–64 bytes…"
        , userName = "alice"
        , userDisplayName = "Alice"
        }
    saveCredential credential

    -- Every login: verify a fresh signature.
    credentials <- loadCredentials
    authenticate defaultOptions rp credentials >>= \case
        Right verified -> startSession (verifiedCredential verified)
        Left failure -> print failure
```

Build with `-threaded`. Storing credentials is up to your application. They contain only public data: the RP ID, the credential ID and the public key.

### Approvals that others can check later

`authenticateChallenge` takes the challenge from you, for example a digest of the record the user approves, and also returns `AssertionEvidence`: the raw, public bytes of the signed response. Store them next to the record. Anyone holding the stored credential can check them again later, without the phone:

```haskell
Right (_, evidence) <- authenticateChallenge defaultOptions rp (digest record) credentials
-- later, anywhere:
verifyEvidence credential (digest record) evidence   -- Either VerifyError VerifiedAssertion
```

The challenge must be at least 16 bytes (enforced) and unique to what is approved (your responsibility; a reused challenge allows replay). `es256KeyBytes` and `es256KeyFromBytes` encode the public key for storage.

### Options

```haskell
defaultOptions
    { optionShowQR = myRenderer           -- draw the QR yourself (TUI, file, …)
    , optionProgress = print              -- WaitingForPhone | PhoneNearby | ChannelEstablished
    , optionProximityTimeout = 60_000     -- ms to wait for the phone's BLE advertisement (1..600000)
    }
```

### Errors

```haskell
data HasskeyError
    = QRConfigurationFailed QRPayloadError
    | QRDisplayFailed QRRenderError        -- e.g. the console cannot show the symbol
    | ProximityFailed BLEScanError         -- Bluetooth off, timeout, …
    | ChannelFailed TunnelError            -- network, TLS, Noise
    | AuthenticatorFailed CTAPError        -- user cancelled, malformed response, …
    | VerificationFailed VerifyError       -- wrong RP, no UV, bad signature, …
```

## RP IDs without a domain

| RP ID | When |
|---|---|
| `<app>.<uuid>.hasskey.invalid` | Default. The UUID is generated once and persisted by `loadOrCreateRealm`. Creation is atomic and safe against concurrent processes and crashes. |
| `hasskey.test` | Tests and demos. |
| `thirdPartyRPId "example.com"` | Explicit opt-in, for credentials you are entitled to use. Returns `Either RealmError RPId`; the name is validated as a domain name and `*.hasskey.invalid` / `hasskey.test` impersonation is refused. |

`.invalid` and `.test` are reserved names (RFC 2606) that nobody can own. To share a realm between machines, copy the realm file or call `parseRealmRPId`. See [docs/relying-party-ids.md](docs/relying-party-ids.md).

## Try it

```sh
cabal run hasskey-demo -- register --rp=test
cabal run hasskey-demo -- authenticate --rp=test
```

Drop `--rp=test` to use a local realm instead of `hasskey.test`.

## Platform support

| | Status |
|---|---|
| Windows 11 → iPhone | Registration and authentication verified on a device |
| Windows 11 → Android | Implemented, not yet tested on a device |
| Linux (BlueZ) → iPhone / Android | BLE scanner implemented; not yet tested on a device |
| macOS, FreeBSD | Portable core; BLE scanner not yet implemented |
| PXP BLE data channel (L2CAP) | Not yet implemented; the WebSocket tunnel is used |

## Installation notes

`tls` pulls in `serialise` and `cborg`, whose upper bounds predate GHC 9.14. Until Hackage revisions lift them, add this to your `cabal.project`:

```cabal
allow-newer: serialise:base, cborg:base, serialise:ghc-prim, cborg:ghc-prim, serialise:time
```

On Windows, building needs the Windows 10/11 SDK (C++/WinRT headers). `Setup.hs` finds it through `WindowsSdkDir` or under `Program Files (x86)\Windows Kits\10`. On Linux, building needs the `gio-2.0` development files (e.g. `libglib2.0-dev` on Debian/Ubuntu), and scanning needs BlueZ running with a powered adapter.

## How it works

```
terminal ── QR (identity key + secret) ──────────────▶ phone camera
terminal ◀── BLE advertisement (proximity check) ─── phone
terminal ◀══ Noise KNpsk0 over wss:// tunnel ════════▶ phone
          CTAP2 makeCredential / getAssertion
terminal: verify RP ID hash, UP, UV, credential, ES256 signature
```

Details are in [docs/protocol.md](docs/protocol.md).

## Security

A successful `authenticate` proves that the private key behind a stored public key signed this login's fresh challenge, for this RP ID, after user verification on the phone. Registration proves less: whoever scans the QR code registers their phone, nothing in the response is signed by the new key, and no attestation is verified — so who may register is your application's decision, and a credential should be activated only after a successful assertion. The QR code itself is a bearer secret: show it only to the intended user, and mind that the default renderer writes it to stdout, which may be logged. BLE proximity can be relayed and is not proof the phone is in the room. See [docs/security.md](docs/security.md) for the threat model.

hasskey has not had an independent security review yet.

## Documentation

- [Requirements](docs/requirements.md)
- [Architecture](docs/architecture.md)
- [Protocol reference](docs/protocol.md)
- [RP IDs without a domain](docs/relying-party-ids.md)
- [Security](docs/security.md)
- [Testing](docs/testing.md)

## Standards

FIDO CTAP 2.3 · FIDO Proximity Exchange Protocol 1.0 (Working Draft, 2026-07-17) · W3C WebAuthn Level 3

## License

[Apache-2.0](LICENSE)
