# Changelog

## Unreleased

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
