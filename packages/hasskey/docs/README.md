# hasskey documentation

| Document | Contents |
|---|---|
| [requirements.md](./requirements.md) | Goals, scope, functional, security and non-functional requirements, acceptance criteria |
| [architecture.md](./architecture.md) | Components, module map, ceremony flow, platform boundary, build |
| [protocol.md](./protocol.md) | Wire-level reference: QR payload, BLE advertisement, tunnel, Noise, CTAP2, WebAuthn checks |
| [relying-party-ids.md](./relying-party-ids.md) | RP IDs that need no domain: the local realm, its persistence, and authenticator acceptance |
| [security.md](./security.md) | Threat model, trust boundaries, secret handling, fail-closed rules |
| [testing.md](./testing.md) | Test vectors, negative tests, mutation testing, device test matrix |

Specification versions referenced throughout:

| Specification | Version |
|---|---|
| FIDO CTAP | 2.3 Proposed Standard (2026-02-26) |
| FIDO Proximity Exchange Protocol (PXP) | 1.0 Working Draft (2026-07-17) |
| W3C Web Authentication | Level 3 |

PXP is a Working Draft. Where it leaves details to reference code, hasskey follows Chromium's `device/fido/cable/` implementation; [protocol.md](./protocol.md) marks each such point.
