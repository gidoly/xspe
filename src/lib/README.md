# src/lib - file formats, codecs and the pieces any machine may use

Package `LIB` (uses `CL` and `CORE`). Runtime code over guest memory (the
static subset of [docs/lisp.md](../../docs/lisp.md)), except SHA-1, which
runs at compile time. A machine's loader (the PS3's: `src/sys/ps3/loader`)
uses it and adds what is its own.

| File | Contents |
|---|---|
| `util.lisp` | `FMT-E-` status codes, `say` (the log, `*fmt-verbose*`), the staging area (a bump allocator in guest memory), guest byte helpers (`guest-move`, `le32`, `bytes=`, `cstr-len`, ...) |
| `sched.lisp` | `define-event-slots`: a machine's event slots (each device's next event at a cycle of its clock), `sched-in`, `sched-cancel`, the earliest in `*next-event*`, and the events due run in deadline order; `run-until-frame-end`, `run-frames` and `run-slice`, a machine's single-frame, multi-frame and step-slice run loops |
| `picture.lisp` | `define-picture-hash` (a picture's FNV-1a hash from its size and pixels: what `--frame-hash` prints) `define-picture-show` (the picture through the presenter) and `picture-frame-end` (at a frame's end: shown one in N, its hash said every N) |
| `gstruct.lisp` | `define-guest-struct`, `guest-ref`, `guest-set`, `guest-offset`, `guest-sizeof`: layouts in guest memory, by name, expanded to plain accesses |
| `hosts.lisp` | the `defhost`s of host files read into guest memory, the command line, text output; in-memory references (`ref-host-file-put`); `arg-file-load`, a file a command-line argument names, its size held to limits and read whole |
| `audout.lisp` | the audio state's output ([docs/audio.md](../../docs/audio.md)): the host's ring written in place in the host's sample format (s16le, s16be, s8, u8), its periods committed and given back (`host-audio-info`, `-open`, `-commit`, `-played`), a host that is a card waited for (`-wait`); `audio-put`, one 48 kHz f32 stream over it |
| `media.lisp` | the media layer's `defhost`s: encoded audio packets to 16-bit PCM, pictures to ARGB, RGBA, RGB or grey pixels with their colour components and model (FFmpeg in the unix resolute's `media.c`); a stand-in decoder for the tests |
| `inflate.lisp` | zlib (RFC 1950) and DEFLATE (RFC 1951), guest to guest, Adler-32 checked |
| `deflate.lisp` | DEFLATE and zlib compression, guest to guest: one block of the fixed Huffman codes over an LZ77 hash chain in the 32 KiB window |
| `zstd.lisp` | Zstandard frames ([RFC8878]) and ZBIC frames (`zbic-frame`, `zstd-frame-wide`, `zbic-frame-wide`) unpacked, guest to guest (flat or wide), their XXH64 checked |
| `keyfile.lisp` | a keys file of `name = hex` lines (the Switch's prod.keys and title.keys, the 3DS's aes_keys.txt): staged whole, a key found by its name, the first line of a name taken and a later one with another value said |
| `png.lisp` | PNG: the chunks (CRCs checked), every colour type and depth, the five filters, Adam7, tRNS; decoded to 8-bit RGBA or ARGB |
| `elf.lisp` | ELF64 headers, program headers, `elf-check` (for a machine), PT_LOAD segments |
| `cfi.lisp` | DWARF call frame information of a loaded module: `.eh_frame_hdr`'s table, `.eh_frame`'s CIEs and FDEs, each function's CFA rows and saved registers, its LSDA's call sites and landing pads (`XSPE_CFI`, not in every build) |
| `jclass.lisp` | Java class files ([JVMS21] chapter 4): the version, the constant pool, fields, methods and their `Code` attributes, indexed in guest memory; the `StackMapTable` located, not read or trusted (no verifier) |
| `iso.lisp` | ISO 9660: the volume, directories, multi-extent files, lookup by path, the Joliet tree for a machine that asks for it; `iso-read`, which a machine with encrypted discs defines again |
| `net.lisp` | the network state: the sockets of a machine on a backend that knows no machine (`loop`: loopnet; `off`: no socket), a constant count for each machine (`XSPE_MACHINE_NET_SOCKETS`, 32 when the machine names none), the call's address (IPv4 and IPv6, with a sub-port under the port: the Vita's P2P virtual port, 0 elsewhere), the options and their kinds, the poll set, Linux's numbers; each machine's socket layer lays its own descriptors, sockaddrs and errors over it |
| `loopnet.lisp` | a console's network with none, the state's `loop` backend: as many sockets as the state that reach the console itself alone (127.0.0.0/8), streams (a connect made at once into the listener's backlog) and datagrams, in rings of 64 KiB in the staging area, each taken at its socket's first open; Linux's error numbers, a machine's service laying its own call and numbers over it |

The cryptographic algorithms in package `LIB` (`sha1.lisp`, `aes-modes.lisp`, `mac.lisp`, `sha256.lisp`) live in
`src/core/crypto` (its [README](../core/crypto/README.md)) and are loaded by `src/lib/files.cmake` in the same order
after `media.lisp`. The Opus decoder is an area of its own, `src/lib/opus` (package `LIB.OPUS`, its [README](opus/README.md)), loaded
only by the machines that decode Opus; so is the Mii, `src/lib/mii` (package `LIB.MII`, its [README](mii/README.md)),
loaded by the machines with Miis. ACPI tables and AML are one too, `src/lib/acpi` (package `LIB.ACPI`, its
[README](acpi/README.md)), loaded by the machines with ACPI and by tools/acpi.

The flattened devicetree is another, `src/lib/fdt` (package `LIB.FDT`, its [README](fdt/README.md)): blobs and
sources read and written as dtc 1.7.1 does, and a machine's tree built from Lisp; loaded by the machines that boot
a kernel with a devicetree and by `tools/fdt`.

Tests: `lib_cipher` and `lower_lib_cipher` (XTS and SHA-256 against known answers, `tests/lib/cipher.lisp`),
`tests/sys/ps3/loader/*.lisp` (through the PS3 loader), `hle_nid`
(SHA-1), `hle_pngdec` and `lower_png` (PNG), `jvm_clsread` (Java class files), `lib_loopnet` and
`lower_lib_loopnet` (the loopback network, `tests/lib/loopnet.lisp`), `lib_net`, `lower_lib_net` and `lib_net_off`
(the network state, `tests/lib/net.lisp`, `tests/lib/netoff.lisp`).
