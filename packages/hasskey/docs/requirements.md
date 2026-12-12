# Requirements

## 1. Purpose

hasskey gives Haskell command-line programs passwordless authentication with a phone as the authenticator. The user scans a QR code shown in the terminal and confirms on the phone; the program verifies the result cryptographically.

All transport, protocol handling and signature verification live in the library, so an application needs no knowledge of OS authentication facilities or FIDO internals.

## 2. Principles

- An independent Haskell library, usable by any application, commercial or not.
- FIDO2 public-key authentication; iOS and Android built-in passkeys.
- No browser, no GUI, no companion app on the phone.
- No authentication server, no local web server, no web server of the application's own.
- **No domain.** Neither users nor application developers need to own a domain. No DNS registration, web server, central registry or hasskey-operated cloud service is involved (see [relying-party-ids.md](./relying-party-ids.md)).
- The standard PXP tunnel service is used as an encrypted relay only. It never decides authentication and never manages users.
- Protocol logic is implemented in Haskell. Native code (C++) is limited to OS API access.
- Established cryptographic implementations are reused (`crypton`). No custom cryptography or authentication protocol is introduced.
- Feasibility is decided by specifications and reproducible experiments, never by the absence of an existing Haskell library.

## 3. Roles

| Component | Responsibility |
|---|---|
| Application | User accounts, credential storage, access control, sessions |
| hasskey | Ceremony requests, device-to-device transport, verification of results |
| Phone | Private keys, user verification, signatures |

The library never obtains passwords, biometrics or private keys.

## 4. Functional requirements

### FR-01 Registration

Create a new passkey for a user:

1. Build the request and a one-time session.
2. Show a QR code in the terminal.
3. Establish a secure channel to the phone.
4. Ask the phone to verify the user and generate a key.
5. Verify the response.
6. Return the credential to the application. Registration is not proof of possession and no attestation is verified; the application authorizes who may register and activates the credential only after a successful assertion.

An existing credential is never overwritten implicitly.

### FR-02 Authentication

Authenticate with a registered credential:

1. Generate a one-time challenge.
2. Show a QR code.
3. Establish a secure channel.
4. Ask the phone to verify the user and sign.
5. Verify the signature with the stored public key.
6. Return the verified result.

Receiving a response is never by itself a success.

### FR-03 User verification

User verification on the phone is required. The phone chooses the method (biometrics, PIN or another platform method); the library verifies that it happened.

### FR-04 Multiple passkeys

A user may have several passkeys. No user is bound to a single phone or authenticator, so applications can register backups against loss or replacement.

### FR-05 Portable credentials

A stored credential holds what verification needs: credential ID, public key and algorithm, RP ID, user handle, signature counter. It can be persisted and restored, and works on any operating system. Changing PCs does not require re-registration as long as the passkey and the stored credential remain available.

### FR-06 Terminal interface

- The QR code is drawn in the terminal, including Windows Command Prompt and PowerShell.
- Waiting, nearby, connected, success, failure and cancellation are reported.
- A symbol that would not scan is never shown; the caller gets an error instead.
- No TUI framework is required; the QR renderer is replaceable.

### FR-07 Cancellation and failures

The user can cancel at any time. These are distinct errors:

- user verification refused or cancelled
- credential mismatch
- signature failure
- timeout
- Bluetooth unavailable or not permitted
- network failure
- unsupported authenticator or protocol
- malformed response

On failure the connection and all session secrets are discarded; a retry starts a new session.

## 5. Security requirements

| ID | Requirement |
|---|---|
| SR-01 | Follow CTAP 2.3 and WebAuthn Level 3. PXP 1.0 is a Working Draft: its version is pinned and interoperability is confirmed on devices. |
| SR-02 | Verify at least: challenge, single use of the request, credential ID, RP ID hash, client data, user presence, user verification, signature, counter. A counter alone never proves misuse (synced passkeys report 0). |
| SR-03 | Scope passkeys per relying party. Each application sets its own RP ID explicitly. The library is not a generic client for credentials registered with third-party services. Claiming a web origin is never a security argument. |
| SR-04 | Proximity is checked as the standard prescribes, with its limits stated: advertisements can be relayed or cached, so it is not proof of physical presence. Encryption, peer authentication and integrity are mandatory. QR secrets are never reused across sessions, and the QR URI is a bearer secret. |
| SR-05 | The library never logs or persists session keys, transient secrets or QR contents; the QR URI is a bearer secret exposed through the public API and the default stdout renderer, so applications must not log or persist it either. Randomness comes from a CSPRNG. |
| SR-06 | Fail closed. When a result cannot be confirmed, authentication fails. Network errors, verification errors and unsupported environments never skip a check. |
| SR-07 | The library proves use of the private key matching a stored public key, and user verification on the authenticator. The application vouches for who registered and what they may do. A compromised OS, executable or credential store is out of scope. |

## 6. Non-functional requirements

| ID | Area | Requirement |
|---|---|---|
| NFR-01 | Portability | OS-specific code limited to Bluetooth and console access. Targets: Windows, macOS, Linux, FreeBSD. |
| NFR-02 | Usability | Scanning the QR code and confirming on the phone is all the user does. |
| NFR-03 | Availability | No ceremony step waits forever on an external party: proximity, connect, handshake, the CTAP exchange and shutdown all have deadlines, and inputs from the phone, tunnel and radio are size-bounded. Creating/destroying the OS scanner can still block in the OS. |
| NFR-04 | Maintainability | Changes to cryptography, protocol, transport or display do not leak into the public API. |
| NFR-05 | Privacy | No telemetry, no collection of user data. |
| NFR-06 | Independence | No dependency on a particular application, cloud identity provider or database. |
| NFR-07 | Compatibility | Breaking changes to the persisted format and public API are versioned. |
| NFR-08 | Distribution | Installable from Hackage as an ordinary Cabal package. |
| NFR-09 | Toolchain | GHC 9.14 and Cabal. |

## 7. Public interface

| Function | Input | Output |
|---|---|---|
| `register` | options, RP ID, RP name, user | verified `StoredCredential` or error |
| `authenticate` | options, RP ID, stored credentials | `VerifiedAssertion` or error |
| `authenticateChallenge` | options, RP ID, caller's challenge, stored credentials | `VerifiedAssertion` and `AssertionEvidence`, or error |
| `verifyEvidence` | stored credential, challenge, evidence | `VerifiedAssertion` or error (pure, no phone) |

The application never drives individual protocol steps. `Options` sets the QR renderer, progress reporting and proximity timeout. `VerifiedAssertion` cannot be constructed without verification.

## 8. Application responsibilities

Not implemented by the library:

- user accounts
- approval of first and additional registrations
- storing, revoking and deleting credentials
- account recovery after device loss
- login sessions
- roles and permissions
- encryption and access control of business data
- electronic signatures on business records

Authentication is not authorization, and a passkey assertion is not a document signature.

## 9. Scope

In scope: Windows 11 CLI to iOS and Android passkeys over QR, BLE proximity and the standard tunnel service, verified in Haskell.

Out of scope:

- USB and NFC authenticators
- direct use of the OS platform authenticator
- persistent pairing that skips the QR code
- an authenticator implementation on the phone
- a tunnel server operated by hasskey
- the full WebAuthn feature and extension set

Planned: the PXP local BLE data channel (L2CAP), and BLE scanning on macOS, Linux and FreeBSD.

## 10. Acceptance criteria

A platform is supported when all of these hold. Current results are in [testing.md](./testing.md).

| ID | Criterion |
|---|---|
| AC-01 | The phone's stock camera reads the QR code. |
| AC-02 | A new passkey can be registered. |
| AC-03 | The passkey authenticates with user verification. |
| AC-04 | A response from another credential is refused. |
| AC-05 | Replay of an earlier response is refused. |
| AC-06 | Tampered signatures and challenges are refused. |
| AC-07 | Responses without user verification are refused. |
| AC-08 | A connection without the proximity advertisement is refused (relay limits stated in security.md). |
| AC-09 | Retry works after cancellation and timeout. |
| AC-10 | The same stored credential authenticates on another OS. |
| AC-11 | Several registered passkeys can be used. |
| AC-12 | Network failure ends the ceremony safely. |

Test vectors, unit tests, property tests and device interoperability tests are required, and an independent security review precedes a stable public release.
