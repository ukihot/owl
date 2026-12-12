# Testing

```sh
cabal test
```

The suite never touches host state such as OS credential stores or user directories. Anything written goes to a temporary directory that is removed afterwards.

## 1. Independent vectors

Expected values come from implementations other than hasskey, so a self-consistent but wrong encoder cannot pass.

| Area | Source of the vectors |
|---|---|
| QR CBOR map, both flows | Fixed byte vectors, checked with a test-only independent CBOR decoder against the types Chromium expects (key 5 as text) |
| BLE advertisement | HKDF and HMAC-SHA256 from the Python standard library; AES-256-ECB and HMAC-SHA256 from .NET `System.Security.Cryptography` |
| Tunnel domains, tunnel ID, PSK | Node (OpenSSL), written from Chromium's algorithm |
| Noise handshake | A Node (OpenSSL) implementation of Chromium's responder (`RespondToHandshake`): initial message, response, handshake hash, post-handshake message decryption, ciphertext of a client message |
| CTAP2 | An independently written Node CBOR encoder and OpenSSL ECDSA: exact request bytes, registration response with a COSE key, assertion signature, response without UV |

## 2. Properties

- **`FIDO:/` digit encoding:** round trip, and every remainder width at its boundaries.
- **CBOR integer encoding:** each width boundary.
- **Terminal QR:** the rendered text is parsed back into a module matrix, which must equal the original symbol, including odd row counts.
- **Property tests:** QuickCheck generates valid and invalid inputs together, and checks coverage so both acceptance and rejection are exercised.

## 3. Negative tests

| Layer | Refused inputs |
|---|---|
| QR | Duplicate channels; undeclarable channels; invalid public key; wrong secret length; bad scheme, digits or remainder length on decode |
| BLE | Wrong tag; reserved flags set; wrong lengths; suffix handled without affecting the tag |
| Tunnel | Unassigned domain IDs; wrong subprotocol; text frames; unexpected message types; frame/message size limits; upgrade capture over 16 KiB; the 101st update message; exchange and shutdown deadlines; concurrent exchanges serialized; error text truncated and defanged |
| Noise | Tampered response; wrong length; point off the curve; compressed point; different PSK; 31-byte PSK; replayed message; tampered message; ciphertext from our own direction; nonzero padding; padded length not a multiple of 32; padding length ≥ 32 |
| CTAP | Non-zero status; malformed CBOR; missing or mistyped fields; trailing bytes; EdDSA key; point off the curve; response over 64 KiB; duplicate map keys (top-level, nested, non-shortest, in extensions); indefinite-length CBOR; nesting past 32 levels; descriptor type other than `public-key` |
| WebAuthn | Another RP ID; another challenge; another public key; tampered signature; another credential; no UV; attestation format other than `none`; credential ID of 0 or over 1023 bytes; challenge under 16 bytes |
| Kept evidence | Another challenge; client data of another ceremony; another RP ID; another credential ID; tampered or truncated authenticator data; tampered signature |
| DER signature | Bytes after the sequence; bytes inside the sequence; negative r; negative s; second leading zero on r or s; leading zero before a byte below `0x80`; zero r; zero-length INTEGER; long-form INTEGER length; non-INTEGER tag; INTEGER length past the sequence |
| Realm | Invalid application names, including the 64-character boundary; non-canonical UUIDs; another application's realm file; unreadable realm file (left untouched); realm file over 4 KiB; malformed or impersonating third-party RP IDs |
| Ceremony inputs | Proximity timeout outside 1 ms..10 min; user ID outside 1..64 bytes; challenge under 16 bytes; no candidate credentials — each refused with the QR renderer never called |

Positive counterparts are tested beside them:

- the Node signature, whose r and s both carry sign-padding zeros, is rebuilt from its parts and verifies;
- a minimal INTEGER below `0x80` parses (and then fails only as the wrong value);
- a 63-character application name is valid;
- an existing realm file is loaded byte-for-byte unchanged.

### Realm concurrency and crashes

- **Concurrent initialization:** 16 threads released together initialize the same path, repeated 50 times. All results must be the same realm, equal to the stored file.
- **Interrupted writer:** a partial temporary file left by a killed writer does not block or corrupt a later initialization.

## 4. Mutation testing

Tests that passed from the start are checked by breaking the implementation on purpose, confirming the suite fails, and restoring the source (verified byte for byte). Every mutation below was detected:

- Noise key direction swapped
- prologue changed
- nonce layout changed
- `se` key dropped
- counter limit changed
- advertisement suffix handling changed
- TLD selection changed
- BLE channel declaration allowed
- QR colours changed
- odd-row rendering changed
- RP ID hash check
- UP and UV checks
- credential ID check
- DER trailing-byte and inner-byte checks
- DER negative-number check
- DER leading-zero check
- realm publication replaced by an overwriting rename
- evidence client-data check
- evidence credential-ID check

## 5. Device test matrix

Run with the demo, which stores its realm and public keys in the XDG data directory (`%APPDATA%\hasskey-demo` on Windows):

```sh
cabal run hasskey-demo -- register [--rp=test]
cabal run hasskey-demo -- authenticate [--rp=test]
```

`--rp=test` uses `hasskey.test`. Without it, the realm `hasskey-demo.<uuid>.hasskey.invalid` is used.

| Phone | RP ID | Register | Authenticate and verify |
|---|---|---|---|
| iPhone | `hasskey.test` | Pass (Windows 11) | Pass: ES256 signature, RP ID, UP, UV verified in Haskell |
| iPhone | `hasskey-demo.<uuid>.hasskey.invalid` | Not yet run | Not yet run |
| Android | `hasskey.test` | Not yet run | Not yet run |
| Android | `hasskey-demo.<uuid>.hasskey.invalid` | Not yet run | Not yet run |

For each failure, record:

- the CTAP status byte;
- the phone's message;
- the OS version.

## 6. Acceptance status

| ID | Criterion | Status |
|---|---|---|
| AC-01 | Stock camera reads the QR code | Pass (iPhone) |
| AC-02 | Register a new passkey | Pass (iPhone, `hasskey.test`) |
| AC-03 | Authenticate with user verification | Pass (iPhone, `hasskey.test`) |
| AC-04 | Response from another credential refused | Unit tests |
| AC-05 | Replay refused | Unit tests: a fresh challenge per ceremony; another challenge fails the signature |
| AC-06 | Tampered signature or challenge refused | Unit tests |
| AC-07 | Response without UV refused | Unit tests |
| AC-08 | Connection without proximity refused | By construction: the routing ID and PSK salt exist only in the BLE advertisement. Device refusal test not yet run. |
| AC-09 | Retry after cancellation and timeout | Not yet tested |
| AC-10 | Same credential on another OS | Not yet tested |
| AC-11 | Several registered passkeys | Implemented (allow list); not yet tested on devices |
| AC-12 | Safe termination on network failure | Every failure ends in an error; device fault injection not yet run |
