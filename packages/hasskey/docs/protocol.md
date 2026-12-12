# Protocol reference

The path from terminal to phone is: QR (PXP) → BLE advertisement (proximity) → tunnel service (WebSocket) → Noise KNpsk0 → CTAP2 → WebAuthn verification. Section numbers (§) refer to PXP 1.0 WD (2026-07-17) unless stated otherwise. Points marked **[Chromium]** are left open by the Working Draft and follow `device/fido/cable/` in Chromium.

All HKDF calls are HKDF-SHA256 with `info` = the purpose as a 32-bit little-endian integer.

| Purpose | Value | Output |
|---|---|---|
| EID (advertisement keys) | 1 | 64 bytes |
| Tunnel ID | 2 | 16 bytes |
| PSK | 3 | 32 bytes |

## 1. QR payload (§5.1, §5.3.1)

A session holds a fresh P-256 key pair (ECDH, not ECDSA) and a 16-byte secret, both from the CSPRNG. The QR map is deterministic CBOR (definite lengths, shortest integer widths, ascending integer keys):

| Key | Value |
|---|---|
| 0 | identity public key, compressed SEC1 (33 bytes) |
| 1 | QR secret (16 bytes) |
| 2 | number of known tunnel domains: `0` |
| 3 | current time, seconds since the Unix epoch |
| 4 | omitted (state-assisted transactions are not supported) |
| 5 | flow as a **text string**: `"mc"` (makeCredential) or `"ga"` (getAssertion) |
| 6 | array of data channels; `0` = WebSocket tunnel, `1` = BLE |

Key 5 is a text string because Chromium's parser requires `is_string()` and its encoder writes text, although the WD Go sample shows a byte string. A channel may be declared only if its data transfer is implemented. Only WebSocket is, so declaring BLE fails with `QRChannelNotImplemented BLEChannel`; duplicates fail with `DuplicateQRChannel`.

The CBOR bytes are digit-encoded (§5.1): each 7-byte block, read little-endian, becomes 17 decimal digits. A trailing block of n bytes becomes a fixed width of 3, 5, 8, 10, 13 or 15 digits for n = 1–6. The result is prefixed with `FIDO:/`.

### Terminal rendering

Two module rows are drawn per text line with the upper half block `▀`. Every cell sets both foreground and background to fixed ANSI 256-colour values: 16 (black) and 231 (white). These are cube colours that themes do not remap, so the symbol looks the same on light and dark terminals. On Windows, VT processing and the UTF-8 code page are enabled only for the duration of the write, then restored. A console that cannot enable VT processing gets nothing and the result is `QRTerminalColorsUnavailable`.

## 2. BLE advertisement (§5.4.1)

The phone advertises service data under FIDO service UUID `0000fff9-0000-1000-8000-00805f9b34fb`, sent as 16-bit `0xFFF9`.

The service data is:

- 16 bytes of AES-256-ECB ciphertext;
- a 4-byte tag;
- an optional unauthenticated suffix: a CBOR map `{channel: extra}`, where BLE uses `1: PSM`.

Key derivation and checks, in this order:

1. `HKDF(ikm = QR secret, salt = 32 zero bytes, info = 1)` gives 64 bytes: AES key ‖ HMAC key.
2. Check that the tag equals the first 4 bytes of `HMAC-SHA256(HMAC key, ciphertext)`, in constant time.
3. Only after the tag matches, decrypt the 16 bytes.
4. Require the first plaintext byte (flags) to be `0`.

The plaintext layout:

| Offset | Size | Field |
|---|---|---|
| 0 | 1 | flags (must be 0) |
| 1 | 10 | connection nonce |
| 11 | 3 | routing ID |
| 14 | 2 | tunnel domain ID, little-endian |

The full 16-byte plaintext is kept as the PSK salt. The suffix is kept raw; it is unauthenticated, so a PSM taken from it can be trusted only after the Noise handshake succeeds.

**Proximity is separate from data transfer.** The advertisement is the proximity check and carries the routing information; it can be relayed or cached, so it does not prove the phone is physically near (see [security.md](./security.md) §3). It is received and decrypted whichever data channel the QR declared; the channel declaration only selects how data flows.

## 3. Tunnel service (§6.1.1)

The tunnel domain ID maps to a host:

| Domain ID | Host |
|---|---|
| 0 | `cable.ua5v.com` |
| 1 | `cable.auth.com` |
| 2–255 | unassigned; refused (`UnknownTunnelServerDomain`) |
| ≥ 256 | generated (see below) |

For IDs of 256 and above:

1. Compute `SHA-256("caBLEv2 tunnel server domain" ‖ LE16(id) ‖ 0x00)`.
2. Read its first 8 bytes as a little-endian integer.
3. The low 2 bits select the TLD; the remaining bits, in base32, form the label **[Chromium]**.

Connection:

- Tunnel ID = `HKDF(QR secret, no salt, info = 2)`, 16 bytes.
- URL: `wss://<host>/cable/connect/<routing ID hex>/<tunnel ID hex>`, with lowercase hex.
- Subprotocol: `fido.cable`. `websockets` does not expose response headers, so the bytes read during the upgrade are kept and `Sec-WebSocket-Protocol` must be exactly `fido.cable`; otherwise `TunnelSubprotocolRejected`.
- TLS: `crypton-connection` defaults, validated against the OS certificate store. Verification cannot be disabled.
- Binary frames only (`TunnelUnexpectedTextFrame` otherwise).
- Frame and message size limits are both 256 KiB (the `websockets` defaults are unlimited and are not used). The bytes read during the upgrade are captured only up to 16 KiB, in chunks joined once; a larger upgrade response is rejected rather than truncated.
- The domain is derived from the advertisement, so the terminal connects to a host chosen (within the PXP algorithm) by whoever scanned the QR code; see [security.md](./security.md) §3.
- HTTP redirects are not followed; a redirect response is a connection failure.

The tunnel service sees the routing ID, tunnel ID, ciphertext and connection times. It never sees plaintext or keys.

## 4. Noise handshake (§6.2)

Protocol name: `Noise_KNpsk0_P256_AESGCM_SHA256`. The terminal (client platform) is the initiator; its static key is the QR identity key.

- PSK = `HKDF(QR secret, salt = 16-byte advertisement plaintext, info = 3)`, 32 bytes. The WD text says "the advertisement"; the reference code passes the 16-byte plaintext, and hasskey does the same.
- Prologue: the single byte `0x01`.

Initiator:

1. `InitializeSymmetric(protocol name)`, `MixHash(prologue)`.
2. `MixHash(identity public key, uncompressed X9.62, 65 bytes)`.
3. `MixKeyAndHash(PSK)`.
4. Generate an ephemeral key; `MixHash(e)`, `MixKey(e)`.
5. `EncryptAndHash(empty payload)`; send `e ‖ tag`.

Responder message: exactly 65 + 16 bytes.

1. Read `re`; `MixHash(re)`, `MixKey(re)`.
2. `MixKey(DH(e, re))`, then `MixKey(DH(identity, re))`.
3. `DecryptAndHash` the 16 bytes; the payload must be empty (`HandshakePayloadNotEmpty`).

Peer points must be valid, uncompressed P-256 points (`InvalidPeerPoint`). ECDH uses `crypton`'s `Crypto.PubKey.ECC.P256`; the shared value is the x coordinate.

Further details:

- **Handshake AEAD nonce [Chromium]:** a 4-byte big-endian counter followed by 8 zero bytes.
- **Split [Chromium]:** `HKDF2(ck, empty)`. The initiator writes with the first key and reads with the second.

## 5. Transport messages (§6.2)

- AES-256-GCM with empty associated data.
- Nonce: 8 zero bytes followed by a 32-bit big-endian counter, kept per direction. A counter reaching 2²⁴ − 1 ends the session (`SequenceExhausted`).
- Padding: the plaintext is padded to a multiple of 32 bytes. The last byte holds the padding length (under 32) and every padding byte before it is zero. A padded length that is not a multiple of 32, a padding length of 32 or more, or a nonzero padding byte is `InvalidMessagePadding`, even when the AEAD tag verified.
- **First message from the phone [Chromium]:** the post-handshake message is a bare CBOR map with no type byte. Key 1 is the phone's getInfo.
- After that, every message starts with a type byte: `0` shutdown, `1` CTAP, `2` update, `3` JSON.
- A CTAP transaction sends `0x01 ‖ command ‖ CBOR` and waits for a type-1 reply. Type-2 updates that arrive meanwhile are skipped, at most 100 of them (`TunnelTooManyUpdates` beyond that); any other type is `TunnelUnexpectedMessage`. The whole exchange has a 30-second deadline, as do connect, handshake and the type-0 shutdown that ends the session. Exchanges on one tunnel are serialized by a lock, so concurrent calls cannot reuse a Noise counter.

## 6. CTAP2

Requests use canonical CBOR (`cborg` `Term`).

**authenticatorMakeCredential (0x01):**

| Key | Value |
|---|---|
| 1 | clientDataHash |
| 2 | `{id: RP ID, name: RP name}` |
| 3 | `{id: user handle, name, displayName}` |
| 4 | `[{alg: -7, type: "public-key"}]` (ES256 only) |
| 7 | `{rk: true, uv: true}` |

Attestation is neither requested nor verified.

**authenticatorGetAssertion (0x02):**

| Key | Value |
|---|---|
| 1 | RP ID |
| 2 | clientDataHash |
| 3 | allow list `[{id, type: "public-key"}]`, when credentials are given |
| 5 | `{up: true, uv: true}` |

**Responses** start with a status byte, and only `0x00` carries a body (`CTAPStatus` otherwise). Responses are untrusted and capped at 64 KiB including the status byte (`ResponseTooLarge`). The body must be definite-length CBOR (`IndefiniteLengthCBOR` otherwise), nested at most 32 levels (`CBORNestingTooDeep`), with no duplicate map keys at any level (`DuplicateMapKey`, including differently-encoded equal keys). Types, lengths and trailing bytes are checked (`MalformedCBOR`, `MissingField`, `InvalidField`, `TrailingBytes`). A getAssertion credential descriptor whose `type` is present must say `"public-key"`; an omitted type is accepted, as CTAP allows.

authData is parsed into:

- RP ID hash (32 bytes);
- flags: UP `0x01`, UV `0x04`, AT `0x40`;
- signature counter (big-endian 32-bit);
- the attested credential data when AT is set: AAGUID, credential ID, and a COSE key.

The COSE key must be EC2, ES256 (`alg -7`), on P-256, with 32-byte coordinates forming a valid point; anything else is `UnsupportedCredentialKey`.

## 7. WebAuthn verification

There is no browser, so client data is produced by hasskey in WebAuthn field order:

```json
{"type":"webauthn.get","challenge":"<base64url>","origin":"hasskey:<RP ID>","crossOrigin":false}
```

`type` is `webauthn.create` for registration. Its SHA-256 is the clientDataHash, which binds the one-time 32-byte challenge, the ceremony and the RP ID. The origin is not a web origin and makes no claim to one.

**Registration** (`verifyRegistration`) requires:

- attestation format `none` (`UnsupportedAttestationFormat` otherwise; no attestation is verified);
- the RP ID hash to equal `SHA-256(RP ID)` (constant-time comparison);
- UP and UV to be set;
- attested credential data to be present, with a credential ID of 1..1023 bytes and an ES256 key.

Registration is not proof of possession: activate the credential only after an assertion.

**Assertion** (`verifyAssertion`) requires:

- the RP ID hash to match;
- UP and UV to be set;
- the returned credential ID to be one that was offered;
- a valid ES256 signature, by the stored key, over `authData ‖ clientDataHash`.

The signature counter is reported, not enforced: synced passkeys keep it at 0.

The signature is strict DER (X.690):

- `SEQUENCE { INTEGER r, INTEGER s }` with short-form lengths and no bytes inside or after the sequence;
- each INTEGER is non-empty, minimal and non-negative: a leading `0x00` only as sign padding before a byte ≥ `0x80`; a first byte ≥ `0x80` (a negative number) is refused;
- r and s are positive.

Any deviation is `MalformedSignature`; a well-formed signature that does not verify is `SignatureInvalid`.

`VerifiedAssertion` has no exported constructor; holding one means every check passed. Its `unauthenticatedUserId` is the exception: the user handle is not signed, so that field is a claim by the authenticator, not a verified fact. When the stored credential records its user handle, a differing claim is refused.

**Kept evidence** (`AssertionEvidence`: credential ID, authenticator data, client data JSON, signature) lets an assertion be verified again later. `verifyEvidence` requires the kept client data to equal, byte for byte, the client data that the given challenge and the credential's RP ID produce (`ClientDataMismatch` otherwise). It parses the authenticator data (`MalformedAuthenticatorData`) and then applies every assertion check above. The user handle is not kept. With `authenticateChallenge` the caller supplies the challenge (at least 16 bytes, enforced; uniqueness is the caller's responsibility) and must make it unique to what is approved; `authenticate` draws a fresh random one. `verifyEvidence` likewise refuses challenges under 16 bytes.
