# Security

## 1. What a success means

A `VerifiedAssertion` means that:

- the private key matching a stored public key signed this ceremony's fresh challenge;
- the signature was made for this RP ID;
- the phone reported user presence and user verification.

It does not say who first registered the key or what that person may do. Those are the application's decisions.

Two fields are easy to over-read:

- `verifiedUserId` is **not authenticated**. The user handle in a getAssertion response is not covered by the signature; it is whatever the authenticator chose to send. Despite the name (kept for compatibility), it must never decide which account signed in — that is `verifiedCredential`.
- A successful `register` is **not proof of possession** and not attestation. Nothing in a registration response is signed by the new key, and no attestation statement is verified (format `none` is required). Whoever scans the QR code and approves on their phone becomes the credential's holder: showing the QR code *is* the registration authorization. Activate a credential only after a successful assertion with it.

## 2. Trust boundaries

| Party | Trusted for | Not trusted for |
|---|---|---|
| Phone (authenticator) | Holding private keys, verifying the user | Anything it sends: every response is parsed strictly and verified |
| Tunnel service | Relaying bytes | Confidentiality, integrity, authentication, routing correctness |
| BLE radio environment | Nothing | Advertisements are authenticated with the QR-derived HMAC key before decryption. Proximity is only as strong as the radio path: a relay can forward the advertisement (and a cached advertisement can be replayed while the ceremony waits), so this proves the phone answered *somewhere reachable by radio*, not that it is physically next to the terminal. |
| OS certificate store | TLS server identity of the tunnel service | Protecting the ceremony (Noise protects it end to end regardless) |
| Local OS, executable, credential storage | Assumed not compromised | Defending against their compromise is out of scope |

## 3. How each threat is handled

| Threat | Defense |
|---|---|
| Remote attacker without the QR code | The PSK and tunnel ID derive from the QR secret, so the Noise handshake cannot complete without it. |
| Relay from far away | The PSK also mixes in the BLE advertisement plaintext, so completing the handshake requires the advertisement. That is a proximity *hint*, not proof of physical presence: BLE advertisements can be relayed over distance, and a cached advertisement remains usable while the ceremony waits. Do not treat a successful ceremony as proof the phone was in the room. |
| Registration by the wrong person | None in the library: whoever scans the QR code registers their phone. The application must authorize registration (who may register, for which account) and activate the credential only after an assertion proves possession. |
| Tunnel operator or network attacker | Noise KNpsk0 with AES-GCM; the operator sees routing ID, tunnel ID, ciphertext sizes and timing only. |
| Tampered or replayed transport messages | Per-direction counters in the AEAD nonce; GCM tags; a counter limit. |
| Replay of an old assertion | `authenticate` draws a fresh 32-byte challenge bound into clientDataHash. With `authenticateChallenge`/`verifyEvidence` the challenge is the caller's: hasskey enforces only a 16-byte minimum, and freshness/uniqueness (hence replay resistance) is the caller's responsibility. |
| Assertion for another RP | RP ID hash check. |
| Assertion by another credential | The returned credential ID must be one offered; the signature must verify with that credential's key. |
| Missing user verification | UV is requested and required. |
| Signature encoding ambiguity and parser confusion | Strict DER: minimal, non-negative INTEGERs, short lengths, no trailing or inner bytes. That removes *encoding* ambiguity only; it does not impose low-s, so the ECDSA malleability `(r, n-s)` remains, as in WebAuthn generally. Do not use the signature bytes as a unique identifier. |
| Unexpected key types | ES256 on P-256 only; points are validated. |
| Downgraded TLS | Certificate validation cannot be turned off. |
| Malformed or oversized input | Length, type and trailing-byte checks at every layer; bounded BLE buffers and queues. WebSocket frames/messages are capped at 256 KiB, the HTTP upgrade capture at 16 KiB, CTAP responses at 64 KiB with definite-length CBOR only, at most 32 nesting levels and no duplicate map keys; the Linux device cache is capped and evicts. |
| Connecting to an attacker-chosen host | The tunnel domain comes from the phone's advertisement: assigned IDs map to the two known tunnel services, and IDs ≥ 256 map to a generated `cable.<label>.<tld>` name by the PXP algorithm. hasskey therefore connects (TLS, port 443, path `/cable/connect/…`) to a host derived from unauthenticated advertisement data — the advertisement is authenticated only as coming from whoever scanned the QR code. That is the PXP design, but it is an SSRF-shaped residual: a QR scanner can make the terminal open a TLS connection to a generated domain. The name cannot be chosen freely (it is a hash of the 16-bit ID), and nothing but the handshake is sent. |
| Stalled peers | A deadline on the proximity wait (caller-set, 1 ms..10 min), on connect and handshake, on the whole CTAP exchange including its update messages (at most 100), and on shutdown. Creating or destroying the OS BLE scanner itself can still block in the OS; that is not bounded. |

## 4. Secrets

| Secret | Lifetime | Handling |
|---|---|---|
| QR secret, identity private key | One ceremony | Process memory only, but the `FIDO:/` URI is a bearer secret: anyone who scans it can complete the ceremony as the phone side. It is obtainable from the public API (`qrSessionUri`, and the `QRSession` handed to the renderer), so treat it like a password while the ceremony runs. The default renderer writes it to standard output as a QR symbol; if stdout is logged, captured or shared, the ceremony is exposed to whoever reads it. Show it only to the intended user. |
| PSK, Noise chaining key, transport keys | One ceremony | Process memory only; discarded with the session. |
| Challenge | One ceremony | Fresh from the CSPRNG for `authenticate`; caller-supplied (minimum 16 bytes enforced, uniqueness is the caller's responsibility) for `authenticateChallenge`. |

hasskey itself never logs or writes these to disk; what the application does with the QR URI and with error values is its own responsibility. `TunnelIOFailed` carries truncated exception text, which is not guaranteed free of session details such as a connect path. The Haskell runtime does not guarantee zeroization of heap values; memory disclosure on a compromised host is out of scope (§2).

Persistent data is public by nature:

- the realm file (RP ID);
- `StoredCredential` (RP ID, credential ID, public key), which the application stores.

## 5. Fail closed

- Every error path returns `Left`. There is no fallback to a weaker check, and no "unverified success".
- A failure to stop the BLE scanner discards any advertisement it found.
- A realm file that cannot be read is reported, never replaced. Reading it is size-capped (4 KiB); symlinks are still followed and permissions are not checked, so the directory holding it must be trusted.
- Ceremony inputs (proximity timeout, user ID length, challenge length, candidate credentials) are validated before any QR code is generated or shown.
- Receiving a response is never treated as success; only `verifyRegistration` and `verifyAssertion` produce results.

## 6. Signature counter

Synced passkeys (iCloud Keychain, Google Password Manager) report a counter of 0. hasskey reports the counter and does not require it to increase. An application that tracks counters must not treat a non-increasing counter alone as proof of cloning.

## 7. Open items

- An independent security review before a stable public release.
- PXP is a Working Draft; its version is pinned and re-checked against each revision.
- `verifiedUserId` should be renamed or removed (it is unauthenticated); that is a breaking change awaiting a major release. Likewise `StoredCredential` does not record the user handle, so a credential cannot be matched back to a user handle later.
- Attestation is not verified and low-s is not enforced (see §1 and §3).
- The low-level modules (`Hasskey.CTAP`, `Hasskey.PXP.*`, `Hasskey.WebAuthn`, `Hasskey.Realm`) are public; hiding them behind the `Hasskey` facade would be a breaking change.
- Realm file symlink/permission checks, and bounding OS scanner creation/destruction, are not implemented.
- `TunnelIOFailed` exception text is truncated and defanged, not classified into secret-free categories.
