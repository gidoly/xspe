;;;; spui386m.lisp - the SPU on IA-32: the host register map.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The first half of the SPU -> IA-32 pair (the glue is spui386.lisp), for
;;;; the PS3 on MS-DOS: the register map must be known before emit.lisp
;;;; loads. The SPU's registers are 128 bits wide and the host has no
;;;; register that holds one (no SSE on the Pentium II, and src/isa/i386
;;;; does not describe MMX yet): the plans hold a register as four 32-bit
;;;; words (src/isel/spui386.lisp), read from and written to the state one
;;;; at a time, so the map has no GPR alias and no vector register.
;;;;
;;;; The roles the trampolines use are the ones every guest of the build
;;;; shares (regmap.lisp), so the PPU's map on IA-32 must give the same:
;;;; EBP the state struct, EAX ECX EDX EBX ESI EDI the temporaries (EAX ECX
;;;; EDX EBX have a byte register, which SETcc writes: emit.lisp's
;;;; rec-temp-byte; EAX ECX EDX are what a cdecl call may clobber). The PPU's
;;;; map makes ESI and EDI its aliases in a block that needs no more than
;;;; four temporaries (emit.lisp, rec-choose-hot); the SPU has no alias, so
;;;; its plans may take all six.
;;;;
;;;; :slot-bits 16: block.lisp's address table (the PPU's) has 65536 slots,
;;;; 1.3 MiB, for the memory of a DOS machine; the SPU's blocks are in its
;;;; local code table (lcode.lisp). In a build with the PPU's glue the
;;;; PPU's map comes first and gives these keys.

(in-package :rec)

(define-derived-regmap :spu :state isa.spu::spu :host :i386
  :pins ((:context (ebp) "shared PS3 PPU/SPU IA-32 context base")
         (:scratch (eax ecx edx ebx esi edi) "four SPU words share the PPU IA-32 scratch pool"))
  :keys ((:pc-bits 32) (:slot-bits 16)))
