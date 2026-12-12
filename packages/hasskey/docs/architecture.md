# Architecture

## 1. Overview

```
┌────────────────────────────────────────────────────────────┐
│ Application (CLI, TUI, local business tool)                │
│   user accounts · credential storage · access control      │
└──────────────────────────────┬─────────────────────────────┘
                               │ register / authenticate
┌──────────────────────────────▼─────────────────────────────┐
│ hasskey (Haskell)                                          │
│   Hasskey          ceremonies, options, errors             │
│   Hasskey.Realm    domain-free RP IDs, realm persistence   │
│   Hasskey.WebAuthn client data, verification               │
│   Hasskey.CTAP     CTAP2 requests and responses (CBOR)     │
│   Hasskey.PXP.*    QR, BLE advertisement, tunnel, Noise    │
│   cbits/           OS BLE access only (C++/WinRT)          │
└──────────┬─────────────────────────────────┬───────────────┘
           │ BLE advertisement (proximity)   │ wss:// fido.cable
           │                                 ▼
           │                   ┌──────────────────────────────┐
           │                   │ PXP tunnel service           │
           │                   │ relays ciphertext only       │
           │                   └──────────────┬───────────────┘
┌──────────▼─────────────────────────────────▼───────────────┐
│ Phone: iCloud Keychain / Google Password Manager           │
│   private keys · user verification · signatures            │
└────────────────────────────────────────────────────────────┘
```

The library is a WebAuthn relying party and a CTAP client platform in one process. The phone is the authenticator, reached through the PXP hybrid flow.

## 2. Modules

| Module | Responsibility |
|---|---|
| `Hasskey` | Public API: `register`, `authenticate`, `Options`, `Progress`, `HasskeyError`, `User`; re-exports of results and RP ID functions. |
| `Hasskey.Realm` | `RPId`, `LocalRealm`, `<application>.<uuid>.hasskey.invalid`, `loadOrCreateRealm` (exclusive, atomic, crash-safe creation), `hasskeyTestRPId`, explicit `thirdPartyRPId`. |
| `Hasskey.WebAuthn` | Client data JSON and hash, `verifyRegistration`, `verifyAssertion`, strict DER signature parsing, `StoredCredential`, opaque `VerifiedAssertion`. |
| `Hasskey.CTAP` | Canonical CBOR for authenticatorMakeCredential and authenticatorGetAssertion; response decoding (status byte, authData, attested credential, COSE ES256 key). |
| `Hasskey.PXP.QR` | QR session: P-256 identity key, 16-byte secret, CBOR map, `FIDO:/` digit encoding, channel declaration. |
| `Hasskey.PXP.QR.Terminal` | Theme-independent terminal rendering of the QR symbol. |
| `Hasskey.PXP.BLE` | Advertisement key derivation, authentication and decryption. |
| `Hasskey.PXP.BLE.Scanner` | FFI to the OS scanner; buffer ownership, cleanup and timeouts. |
| `Hasskey.PXP.Tunnel` | Tunnel domain decoding, WebSocket connection, PSK and tunnel ID, message framing, CTAP transactions. |
| `Hasskey.PXP.Noise` | `Noise_KNpsk0_P256_AESGCM_SHA256` handshake and transport cipher, as pure functions. |

Only `Hasskey` is exposed. Every module below it is internal (since 1.1.0.0): the facade re-exports the types a caller needs — error types, realm construction, `QRSession`/`qrSessionUri` for a custom renderer — and nothing that would let a caller assemble an unverified result.

## 3. Ceremony flow

```
Application        hasskey                              Phone          Tunnel service
    │ register /      │                                    │                  │
    │ authenticate ──▶│ challenge ← CSPRNG (32 bytes)      │                  │
    │                 │ QR session ← fresh key + secret    │                  │
    │                 │ draw QR ─────────── camera ───────▶│                  │
    │                 │◀──────── BLE advertisement ────────│                  │
    │                 │ decrypt: routing ID, domain, salt  │                  │
    │                 │ connect wss://<domain>/cable/connect/<routing>/<tunnel>
    │                 │────────────────────────────────────┼─────────────────▶│
    │                 │◀═══ Noise KNpsk0 handshake (PSK from QR secret + salt) ═▶│
    │                 │◀═══ post-handshake message (getInfo) ══════════════════│
    │                 │═══ CTAP2 request (type 1) ═════════════════════════════▶│
    │                 │                                    │ user verification│
    │                 │◀══ CTAP2 response ═════════════════════════════════════│
    │                 │ shutdown (type 0), close           │                  │
    │                 │ verify in Haskell                  │                  │
    │◀── Right / Left │                                    │                  │
```

`Progress` reports `WaitingForPhone`, `PhoneNearby` and `ChannelEstablished`.

Timeouts: the BLE advertisement wait is `optionProximityTimeout` (default 120 s, accepted range 1 ms..10 min; validated, with the user ID length, challenge length and candidate credentials, before any QR code is shown). Connect, handshake, the whole CTAP exchange (including at most 100 update messages) and shutdown each have a 30 s deadline. WebSocket frames/messages are capped at 256 KiB and CTAP responses at 64 KiB. Exchanges on one tunnel are serialized by a lock.

## 4. Platform boundary

C++ code is limited to reading BLE advertisements from the OS. All PXP processing, every decision except the service UUID match, and all cryptography happen in Haskell.

Windows (`cbits/windows_ble.cpp`, `BluetoothLEAdvertisementWatcher`):

- **Service UUID.** Phones advertise FIDO service UUID `0000fff9-0000-1000-8000-00805f9b34fb` as the 16-bit UUID `0xFFF9` (AD type 0x16), because a 128-bit UUID plus 20 bytes does not fit a legacy 31-byte advertisement. Both AD type 0x16 and 0x21 (128-bit) are accepted.
- **Ownership.** C++ copies service data into a 256-byte buffer allocated by Haskell (an AD structure carries at most 252 bytes after a 16-bit UUID), together with the sender address and address type. No memory changes owner across the language boundary.
- **Lifetime.** The scanner is created and destroyed under `mask`, so an asynchronous exception cannot leak the handle or skip the join. WinRT callbacks hold the scanner state through `shared_ptr`, so a callback still running after unsubscription never touches freed memory. The watcher is released before the apartment ends.
- **Back-pressure.** When the queue is full the oldest candidate is dropped, so a flood of nearby advertisements cannot stall the scan.
- **Cleanup failure.** If stopping or joining fails (HRESULT), the result is `BLEScannerCleanupFailed hresult originalFailure` and any advertisement found is discarded (fail closed). A handle whose join failed may still be in use, so it is leaked rather than freed. After an asynchronous exception, cleanup runs first and the exception is rethrown.

Linux (`cbits/linux_ble.c`, BlueZ over D-Bus via GIO) uses the same C ABI
and queueing as the Windows bridge:

- **Discovery.** The first powered `org.bluez.Adapter1` gets
  `SetDiscoveryFilter` with `Transport = le` and `DuplicateData = true`
  (the phone repeats the same service data while it waits), then
  `StartDiscovery`. BlueZ refcounts discovery per D-Bus client, so the
  scan coexists with other Bluetooth users and needs no extra privileges;
  a raw HCI socket would need `CAP_NET_RAW` and fight BlueZ for the
  adapter.
- **Advertisements.** `PropertiesChanged` and `InterfacesAdded` for
  `org.bluez.Device1` carry `ServiceData` keyed by UUID; the entry for
  `0000fff9-…` is queued with the device address and address type
  (`public`/`random` mapped to the Windows bridge's 0/1). A device first
  seen through `PropertiesChanged` alone is completed with one `GetAll`.
  `InterfacesRemoved` drops the device from the cache, and the cache is
  capped at 256 devices with eviction, so a busy or hostile radio
  environment cannot grow it without bound. Device addresses are parsed
  strictly (two hex digits per octet); empty service data is ignored.
- **Failure.** No system bus, no BlueZ or no powered adapter is reported
  by `create` as `BLEScannerUnavailable`, not by the first `next` call.
  The adapter's power state is never changed.
- **Lifetime.** A worker thread owns the `GMainContext`, the D-Bus
  connection and the device cache. Destroy stops discovery on that
  context and joins the thread before freeing anything.

macOS and FreeBSD BLE scanning is not implemented yet; everything above the scanner is portable.

## 5. Build

- GHC 9.14, `GHC2024`, `-Wall` with zero warnings.
- Programs that use hasskey must be built with `-threaded`: `tls` and `websockets` use `registerDelay`, and the BLE FFI blocks.
- On Linux the scanner links `gio-2.0` through `pkgconfig-depends`.
- On Windows the C++/WinRT headers from the Windows SDK are compiled by GHC's bundled MinGW clang with `-std=c++20 -fms-extensions`; lld handles the `/alternatename` linker directives. `Setup.hs` passes the SDK paths in a `preBuild` hook (build info from `preConf` does not reach C++ compilation in Cabal 3.14 and later). The library links `WindowsApp`.
- `tls` depends on `serialise` and `cborg`, whose upper bounds predate base 4.22 and time 1.15. `cabal.project` lifts exactly those bounds with `allow-newer`; projects that depend on hasskey need the same lines until Hackage revisions lift them:

  ```cabal
  allow-newer: serialise:base, cborg:base, serialise:ghc-prim, cborg:ghc-prim, serialise:time
  ```

## 6. Dependencies

| Need | Package |
|---|---|
| Hashes, HKDF, HMAC, AES, AES-GCM, P-256 ECDH and ECDSA, CSPRNG | `crypton` |
| TLS with the OS certificate store | `crypton-connection` |
| WebSocket | `websockets` |
| CTAP2 CBOR | `cborg` |
| QR symbol | `qrcode-core` |
| Windows console | `Win32` |
| POSIX file linking | `unix` |

The QR map uses a small fixed-schema deterministic CBOR encoder (definite lengths, shortest integer widths, ascending integer keys). It is not a general CBOR implementation.
