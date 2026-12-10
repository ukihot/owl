# Security

## 1. What a success means

A `VerifiedAssertion` means that:

- the private key matching a stored public key signed this ceremony's fresh challenge;
- the signature was made for this RP ID;
- the phone reported user presence and user verification.

It does not say who first registered the key or what that person may do. Those are the application's decisions.

## 2. Trust boundaries

| Party | Trusted for | Not trusted for |
|---|---|---|
| Phone (authenticator) | Holding private keys, verifying the user | Anything it sends: every response is parsed strictly and verified |
| Tunnel service | Relaying bytes | Confidentiality, integrity, authentication, routing correctness |
| BLE radio environment | Nothing | Advertisements are authenticated with the QR-derived HMAC key before decryption |
| OS certificate store | TLS server identity of the tunnel service | Protecting the ceremony (Noise protects it end to end regardless) |
| Local OS, executable, credential storage | Assumed not compromised | Defending against their compromise is out of scope |

## 3. How each threat is handled

| Threat | Defense |
|---|---|
| Remote attacker without the QR code | The PSK and tunnel ID derive from the QR secret, so the Noise handshake cannot complete without it. |
| Relay from far away | The PSK also mixes in the BLE advertisement plaintext, so the phone must be within radio range of the terminal. |
| Tunnel operator or network attacker | Noise KNpsk0 with AES-GCM; the operator sees routing ID, tunnel ID, ciphertext sizes and timing only. |
| Tampered or replayed transport messages | Per-direction counters in the AEAD nonce; GCM tags; a counter limit. |
| Replay of an old assertion | Every ceremony uses a fresh 32-byte challenge bound into clientDataHash. |
| Assertion for another RP | RP ID hash check. |
| Assertion by another credential | The returned credential ID must be one offered; the signature must verify with that credential's key. |
| Missing user verification | UV is requested and required. |
| Signature malleability and parser confusion | Strict DER: minimal, non-negative INTEGERs, short lengths, no trailing or inner bytes. |
| Unexpected key types | ES256 on P-256 only; points are validated. |
| Downgraded TLS | Certificate validation cannot be turned off. |
| Malformed or oversized input | Length, type and trailing-byte checks at every layer; bounded BLE buffers and queues. |
| Stalled peers | Timeouts on proximity and on every tunnel step. |

## 4. Secrets

| Secret | Lifetime | Handling |
|---|---|---|
| QR secret, identity private key | One ceremony | Process memory only. `QRSession` hides them behind internal modules. The `FIDO:/` URI is a bearer secret. |
| PSK, Noise chaining key, transport keys | One ceremony | Process memory only; discarded with the session. |
| Challenge | One ceremony | Fresh from the CSPRNG every time. |

None of these are ever logged or written to disk. The Haskell runtime does not guarantee zeroization of heap values; memory disclosure on a compromised host is out of scope (§2).

Persistent data is public by nature:

- the realm file (RP ID);
- `StoredCredential` (RP ID, credential ID, public key), which the application stores.

## 5. Fail closed

- Every error path returns `Left`. There is no fallback to a weaker check, and no "unverified success".
- A failure to stop the BLE scanner discards any advertisement it found.
- A realm file that cannot be read is reported, never replaced.
- Receiving a response is never treated as success; only `verifyRegistration` and `verifyAssertion` produce results.

## 6. Signature counter

Synced passkeys (iCloud Keychain, Google Password Manager) report a counter of 0. hasskey reports the counter and does not require it to increase. An application that tracks counters must not treat a non-increasing counter alone as proof of cloning.

## 7. Open items

- An independent security review before a stable public release.
- PXP is a Working Draft; its version is pinned and re-checked against each revision.
