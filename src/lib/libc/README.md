# src/lib/libc - the C library, declared once

Package `LIBC` (uses `CL` and `CORE`). Each function is one `deflibc` form: what
ISO C says it does ([C23]), and no more. A declaration names no ISA, host, word
size, byte order, character width or number representation, and it has no
variant for a target. The compiler and the cost models are responsible for
speed: report a gap with numbers, do not change the definition.

| File | Contents |
|---|---|
| `form.lisp` | `deflibc`, the words that a body can use, the choices of the implementation (`libc-choose`) |
| `string.lisp` | `<string.h>` over the objects given (ISO C) |
| `strsys.lisp` | `strerror`, `strdup`, `strndup`: they need a text or storage of the system |
| `cform.lisp` | `defcfun`, `defcvar`, `defcdecl`: declarations that need structures, variable arguments, streams or the system, in a typed s-expression form of C's abstract machine |
| `stdio.lisp` | `<stdio.h>`'s streams and files, and POSIX's `fdopen`, `fileno`, `fseeko`, `ftello` |
| `printf.lisp`, `scanf.lisp` | the formatted output and input, narrow and wide, each one engine |
| `wchar.lisp` | `<wchar.h>`'s strings, numbers and wide streams |
| `uchar.lisp` | `<uchar.h>` and the multibyte conversions of `<wchar.h>` in the "C" locale |
| `wctype.lisp` | `<wctype.h>` in the "C" locale |
| `posix.lisp` | the layer of POSIX and GNU: `strnlen`, `strtok_r`, `memmem`, `strcasecmp`, `strncasecmp`, `strcasestr`, `ffs` |
| `glibc.lisp` | the choices of xcc's library |

"C" locale choices: a multibyte character is one byte of codes up to 127, and
anything above is `EILSEQ`, as GNU's C library has it. Refused: `wcsftime`
(there is no `strftime`), `wcstold`, the `L` conversions (`%Lf` writes
`<long double>`; a scan stops), and POSIX's `%m` allocation and `%1$d`.

A `defcfun` becomes C text in a table of the xcc binary
(`tools/xcc/src/libcc.lisp`): the declarations a program uses, and those they
use, are one unit in memory for the preprocessor and the parser. No file is
read. These have no HLE binding.

Users:

- **xcc** (`tools/xcc/src/libc.lisp`): when xcc is built, the declarations become
  constant tables in the xcc binary. A link makes a syntax tree for each
  function that the program uses and does not define.
- **HLE** (`src/os/horizon/nn/libcbind.lisp`): a binding, loaded before the
  declarations, gives the primitives over guest memory. Each declaration is then
  the function `libc:lc-NAME`.
- **Test** (`tests/lib/libc6.lisp`): a binding with 6-bit characters.

Speed gaps of xcc's library against the word-wide C it replaced, as new/old
throughput in a native executable on a Zen 4 host (2026-12-24, medians of 7
alternated runs): `memcmp` 0.36 at 16 bytes, 0.20 at 256 and 0.19 at 64 KiB
(2.2 against 11.4 GB/s); at 16 bytes `memset` 0.63, `strlen` 0.68 and
`memcpy` 0.81. cbcaot has no idiom for a compare or a scan loop; the
maintainer accepts the gap until it has them.

`<stdio.h>`, against the C it replaced, both compiled by xcc with `-O2` and
run natively on the same host (2026-12-24, medians of 5 alternated runs,
load average 15, so take 10% as noise): new/old time per call is 1.07 for
`snprintf` of integers, 1.00 of strings, 1.15 to 1.19 of doubles, 0.99 for
`fprintf`, 1.00 for `fgetc`, 1.08 for `fputc`, 1.14 for `fgets`, and 0.69
for `sscanf` of a double and a word.

The Horizon copy and set hooks (`memcpy`, `memmove`, `memset`) move one byte
for each guest access, where the hand-written ones moved eight. Their speed
in a kit is not measured; the maintainer keeps them as declared.

Limits: the character codes are ASCII only (`:charset`), so a target with
another character set must add its codes. `ffs` takes the value converted to
unsigned.
