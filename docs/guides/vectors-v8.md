# Shared vectors, version 8

Four files gain rows, and each takes its next version number: `signing_v4.json`, `vrf_v4.json`, `zk_v4.json` and
`sigma_refusals_v4.json`. Every row of their earlier versions keeps its name, its inputs and its outcome. An SDK that
follows the specifications passes the new rows with no change to its code.

## `signing_v4.json`: 27 added rows

One section is new, `blsFastAggregate`: `verifyingKeys`, `message`, `signature`, and the `result` as a `verification`
row holds it (`bls-fast-aggregate-case` in `signing-vectors.cddl`).

| Section | Rows | What they pin |
|---|---|---|
| `verification` (708 to 721) | `small-order-a-cofactorless`, `identity-r-cofactorless`, under each of the three Ed25519 rules | a small-order key, and a small-order `R` under an honest key, each with a signature whose equation holds without the cofactor, so ZIP-215 gives `valid` and the strict and libsodium rules refuse the point |
| | `r-point-x-not-below-n`, `r-zero-high-s`, under secp256k1 and P-256 | ECDSA: a signature whose point has `x` at least `n`, reduced before it is compared; and `r = 0` beside a high `s` |
| | `key-x-plus-p`, `signature-x-c1-plus-p`, `signature-x-c0-plus-p`, under BLS | a coordinate that is a valid point's plus `p` is refused, not reduced |
| `keyDecoding` (105 to 109) | `x-plus-p`, for P-256, secp256k1, BIP-340 and tagged Schnorr | the same, for the other curves' keys |
| `blsFastAggregate` (10, new) | `two-keys`, `wrong-message`, `one-key-missing` | the verdicts |
| | `key-and-its-negative-identity-signature`, `no-keys-identity-signature` | keys whose sum is the identity, and no keys, are `invalid` even with the identity as the signature |
| | `no-keys-short-signature`, `no-keys-signature-not-in-G2` | with no keys the signature is still refused if it is malformed |
| | `key-not-in-G1-later-short-key`, `identity-key-short-signature`, `identity-key-signature-not-in-G2` | the order: every width, then the keys, then the signature |

## `vrf_v4.json`: 12 added rows

`rejections` goes from 36 to 48, with the same four rows in each of the three suites:

| Row | What it pins |
|---|---|
| `key-x-zero-sign-bit`, `gamma-x-zero-sign-bit` | `x = 0` with the sign bit set: the RFC 9381 suites refuse the encoding (`InvalidPublicKey`, `InvalidGamma`); draft-03 decodes it, so the key is `SmallOrderPublicKey` and the Gamma `ChallengeMismatch` |
| `gamma-order-8` | a Gamma of small order decodes: `ChallengeMismatch`, not `InvalidGamma` |
| `gamma-not-a-point-s-is-l` | Gamma is decoded before `s` is compared with `L`: `InvalidGamma` |

## `zk_v4.json`: 12 added rows

| Section | Rows |
|---|---|
| `add` | 21 to 23 |
| `mul` | 24 to 25 |
| `pairing` | 22 to 27 |
| `sp1Groth16` | 31 to 32: `public values whose SHA-256 has bit 253 set`, whose digest an implementation that clears two bits and not three gets wrong |
| `groth16` | 17 to 20: `A.y equal to p`, `B and C the identity: B first`, `gamma 129 bytes and delta 127 bytes: gamma first` |

## `sigma_refusals_v4.json`: 7 added rows

`cases` goes from 21 to 28:

| Row | What it pins |
|---|---|
| `depth-64`, `depth-65` | the deepest proposition accepted, and one level more, the deep part not last |
| `threshold-k-negative`, `threshold-k-2^31` | a `k` below 1 is `Threshold`; one that a signed 32-bit integer can't hold is `ThresholdInteger` |
| `threshold-k-and-children-of-the-wrong-kind` | `k` is read first: `ThresholdInteger` |
| `threshold-k-0-at-depth-65` | an outer node's `k` is refused before the depth of its children: `Threshold` |
| `dhtuple-identity-g-and-off-curve-h` | every point is decoded before any is refused as the identity: `NotOnCurve` of `h` |

The bound on leaves and the heaviest proposition have no rows here: a row takes about 400 KB. Each implementation's own
tests cover them.
