# src/core/crypto - cryptographic primitives and modes

Shared cryptographic tables, hashes, ciphers, and message authentication codes
used across guest ISAs, devices, loaders, and HLE services.

Two packages share this folder with zero symbol churn:

- **`CORE` (`XSPE_CORE`, loaded via `src/core/crypto/files.cmake`):** the
  FIPS-197 AES tables shared by both guest ISAs (`src/isa/x86/aes.lisp`,
  `src/isa/a64/crypto.lisp`, `src/isa/a32/crypto.lisp`) and `LIB`.
- **`LIB` (`XSPE_LIB`, loaded via `src/lib/files.cmake`):** guest-memory
  ciphers, MACs, and hashes (in the static subset of
  [docs/lisp.md](../../../docs/lisp.md)), plus compile-time SHA-1 for NID
  generation. Loaded from [src/lib](../../lib/README.md) in the exact load
  order after `src/lib/media.lisp` so `LIB` and its guest-memory primitives
  are already defined.

| File | Package | Contents |
|---|---|---|
| `aes.lisp` | `CORE` | AES ([FIPS197]) S-boxes (`*aes-sbox*`, `*aes-inv-sbox*`) and GF(2^8) multiplication tables (`*aes-mul2*`, `*aes-mul3*`, `*aes-mul9*`, `*aes-mul11*`, `*aes-mul13*`, `*aes-mul14*`) |
| `crc.lisp` | `CORE` | Carryless multiply (`clmul`) and reflected CRC-32 (`crc32-le`) primitives |
| `sha1.lisp` | `LIB` | SHA-1 (FIPS 180-4) at compile time (`sha1-bytes`, `sha1-hex`) for NID derivation |
| `aes-modes.lisp` | `LIB` | AES-128/256 ECB, CBC, CTR, and XTS-AES-128 ([IEEE1619], little- and big-endian tweaks) in place over guest memory |
| `mac.lisp` | `LIB` | runtime SHA-1 (`sha1-start`, `sha1-guest`, `sha1-finish`), HMAC-SHA1 ([RFC2104]), and AES-128-CMAC ([RFC4493]) over guest memory |
| `sha256.lisp` | `LIB` | runtime SHA-256 (FIPS 180-4) single-block compression (`sha256-init`, `sha256-block`) and whole-message hashing (`sha256-message`) |

Tests: `lib_cipher` and `lower_lib_cipher` (`tests/lib/cipher.lisp`),
`hle_nid` (SHA-1), and `dev_tegra_se` (Tegra SE AES/SHA-256).
