# Changelog

## 1.1.0.0 — 2026-12-12

- **Breaking:** `verifiedUserId` is renamed `unauthenticatedUserId`. The
  user handle in an assertion is not covered by the signature; the old
  name claimed a verification that never happened. Migration: rename
  the accessor; decide who signed in from `verifiedCredential`, never
  from the claimed handle.
- **Breaking:** `StoredCredential` gains a `storedUserId :: Maybe
  ByteString` field. `register` records the user handle the credential
  was created for, so a credential can be matched back to its account;
  an assertion claiming a different handle is refused
  (`UnexpectedUserId`). Migration: when reconstructing a stored
  credential, supply the handle if you kept it, else `Nothing` (the
  claimed handle is then reported unchecked, as before).
- **Breaking:** only the `Hasskey` module is public. `Hasskey.CTAP`,
  `Hasskey.PXP.*`, `Hasskey.WebAuthn` and `Hasskey.Realm` are internal;
  the facade now re-exports what callers legitimately need
  (`RealmError`, `mkLocalRealm`, `newLocalRealm`, `realmApplication`,
  `realmUUID`, `QRSession`, `qrSessionUri`, and the error types inside
  `HasskeyError`). Migration: import everything from `Hasskey`.
- Security review hardening. **Breaking:** `thirdPartyRPId` now returns
  `Either RealmError RPId` and validates the name as a domain name,
  refusing whitespace, quotes, backslashes, control characters, overlong
  names and `*.hasskey.invalid` / `hasskey.test` impersonation. New error
  constructors were added to `HasskeyError`, `VerifyError`, `CTAPError`,
  `TunnelError` and `RealmError`.
- Ceremony inputs are validated before any QR code is shown: proximity
  timeout 1 ms..10 min, user ID 1..64 bytes, caller challenge at least
  16 bytes, and at least one candidate credential for the RP ID.
  `verifyEvidence` also refuses challenges under 16 bytes.
- Bounded input everywhere: WebSocket frame/message limits (256 KiB),
  HTTP upgrade capture (16 KiB), CTAP responses (64 KiB, definite-length
  CBOR only, at most 32 nesting levels, no duplicate map keys), realm
  file reads (4 KiB), demo credential reads (8 KiB), and the Linux BLE
  device cache (256 devices, eviction, `InterfacesRemoved`).
- The whole CTAP exchange (including at most 100 update messages) and
  shutdown now have deadlines; concurrent exchanges on one tunnel are
  serialized so Noise counters cannot be reused. Noise padding is
  verified strictly (multiple of 32, padding length under 32, zero
  padding bytes).
- Registration requires attestation format `none` and a credential ID of
  1..1023 bytes; an assertion descriptor type, when present, must be
  `public-key`. Client data JSON-escapes the RP ID.
- Linux BLE bridge: fixed a `GVariant` leak in the `PropertiesChanged`
  path, strict device-address parsing, and empty service data no longer
  reaches `memcpy`.
- The demo refuses to overwrite a stored credential.
- Documentation now states plainly that the claimed user handle is
  unauthenticated, registration is not proof of possession, the QR URI
  is a bearer secret obtainable from the public API, BLE proximity can
  be relayed, strict DER does not impose low-s, and the tunnel domain is
  derived from advertisement data.
- Linux BLE scanner: BlueZ over D-Bus (GIO), same C ABI as the Windows
  bridge. Not yet verified on a real device. Building on Linux needs the
  `gio-2.0` development files.
- Fixed a build failure on non-Windows platforms: `Word32`/`Word8` were
  imported only under `mingw32_HOST_OS` but used unconditionally in
  `BLEScanError`, so the package did not compile on Linux or macOS.

## 1.0.0.0 — 2026-12-10

First release. Verified end to end with an iPhone from Windows 11
(registration and authentication under `hasskey.test`).

- `Hasskey`: `register` and `authenticate`; a `VerifiedAssertion` exists only
  after the signature, RP ID, user presence and user verification checked.
- `authenticateChallenge`, `AssertionEvidence` and `verifyEvidence`: approvals
  bound to a caller's challenge that anyone can verify again later.
- RP IDs without a domain: `<application>.<uuid>.hasskey.invalid`, with the
  UUID created once and persisted (`loadOrCreateRealm`).
- PXP 1.0 WD: QR payload, BLE advertisement decryption (proximity only),
  WebSocket tunnel with `fido.cable`, Noise_KNpsk0_P256_AESGCM_SHA256,
  message padding and counters.
- CTAP 2.x makeCredential / getAssertion (ES256), WebAuthn checks in Haskell.
- Windows BLE scanner (C++/WinRT for OS access only); terminal QR with fixed
  colours that does not depend on the theme.

Not yet: BLE data channel (L2CAP), other platforms' BLE scanning, Android and
the `hasskey.invalid` realm on real devices, independent security review.
