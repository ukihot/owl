# Relying-party IDs without a domain

## 1. Requirement

Neither users nor application developers acquire a domain. No DNS registration, web server, central registry or hasskey-operated cloud service is required to give an application its own passkey scope.

## 2. The local realm

The default RP ID is a **local realm**:

```
<application>.<uuid>.hasskey.invalid
```

| Part | Rule |
|---|---|
| `application` | One lower-case DNS label: 1–63 characters of `a–z`, `0–9`, `-`, not starting or ending with `-`. |
| `uuid` | Canonical lower-case UUID, version 4, from the CSPRNG. |
| `hasskey.invalid` | `.invalid` is reserved (RFC 2606, RFC 6761 §6.4): nobody can own it and it never resolves. |

`mkLocalRealm` validates the parts. `parseRealmRPId` recovers a realm from its RP ID. `realmRPId` renders it.

### Uniqueness is not authenticity

The UUID makes the RP ID unique to one logical realm. It does not authenticate the application. Any local program that knows the RP ID can ask a phone for an assertion under it; the user still has to approve on the phone. Applications that need program authenticity must establish it by other means.

## 3. Persistence

The UUID is created once, when the realm is initialized, and persisted. It is never regenerated per run or per PC. A different UUID is a different RP ID, and existing passkeys would stop matching.

`loadOrCreateRealm path application`:

- **File exists:** it is read, capped at 4 KiB (`RealmFileTooLarge` beyond that). If it holds a realm for another application, the result is `RealmApplicationMismatch`. If it cannot be read or parsed, the result is an error. The file is never replaced. Symlinks are followed and permissions are not checked; keep it in a trusted directory.
- **File absent:**
  1. A new realm is generated and its RP ID plus a newline is written in full to a uniquely named temporary file next to the target (`<path>.<16 hex digits>.tmp`).
  2. The temporary file is published under the target name by an operation that fails if the target exists: `MoveFileEx` without `MOVEFILE_REPLACE_EXISTING` (with `MOVEFILE_WRITE_THROUGH`) on Windows, `link(2)` on POSIX.
  3. The temporary file is then removed.
  4. If publishing fails and the target now exists, another initializer won. Its realm is read and returned.

Guarantees:

- **Concurrent initialization:** any number of processes or threads initializing the same path all return the same realm, the one stored.
- **No overwrite:** an existing realm file is never modified.
- **Crash safety:** the target appears complete or not at all. A process killed while writing leaves only its temporary file, which is never read and does not block a later initialization.
- **Not covered:** power loss before the file system flushes (no `fsync`). A realm file truncated that way is reported as invalid and left in place, never silently replaced.

To use one realm on several machines, copy the realm file or pass its RP ID to `parseRealmRPId`. The passkeys themselves are synced by the phone's platform.

## 4. Other RP IDs

| RP ID | Use |
|---|---|
| `hasskey.test` (`hasskeyTestRPId`) | Tests and demonstrations. `.test` is reserved by RFC 2606. |
| `thirdPartyRPId text` | Explicit opt-in only, for a service whose credentials the caller is entitled to use. Never a default. Returns `Either RealmError RPId`: the text must be a domain name (labels of 1..63 from `a-z A-Z 0-9 -`, no edge hyphens, at most 253 characters, final label not all digits, punycode for internationalized names). Whitespace, quotes, backslashes and control characters are refused, as are `hasskey.invalid`, anything under it, and `hasskey.test`, which must not be impersonated. |

## 5. Why the authenticator can accept a reserved name

WebAuthn Level 3 requires an RP ID to be a valid domain string. Checking that it is a registrable suffix of the caller's origin is the **browser's** job. CTAP does not validate the RP ID format; the authenticator scopes credentials by the string and its SHA-256 hash. A native client platform with no web origin therefore has nothing to check against, and the RP ID only needs to be unique and stable.

If an authenticator ever refuses a reserved name, the domain-free requirement stands:

1. Locate the refusal with evidence: CTAP status byte, phone message, OS logs.
2. Identify the basis of the policy: Public Suffix List, known TLD list, or reserved-name list.
3. Compare alternative forms that keep the requirement, such as other reserved names or names IANA will never delegate as TLDs, using the device matrix in [testing.md](./testing.md).

A refusal is never resolved by making users acquire a domain.
