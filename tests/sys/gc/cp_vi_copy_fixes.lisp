;;;; cp_vi_copy_fixes.lisp - Regression tests for GC/Wii CP linked-mode drain, VI BFBL POFF, and zero-weight copy filter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(gc-reset)

(flet ((rd-cp32 (lo) (logior (ash (gc-read16 (+ lo 2)) 16) (gc-read16 lo)))
       (bp-cmd (reg val)
         (isa.gx:gx-fifo-byte *gx* #x61)
         (isa.gx:gx-fifo-byte *gx* reg)
         (isa.gx:gx-fifo-byte *gx* (ldb (byte 8 16) val))
         (isa.gx:gx-fifo-byte *gx* (ldb (byte 8 8) val))
         (isa.gx:gx-fifo-byte *gx* (ldb (byte 8 0) val))))
  ;; 1. Pre-buffered CP FIFO drain when enabling GPReadEnable | GPLinkEnable (CP_CR = #x0011)
  (dotimes (i 32) (gc-write8 (+ #x00100000 i) 0))
  (gc-write8 #x00100000 #x61) (gc-write8 #x00100001 #x47) (gc-write8 #x00100002 #x00)
  (gc-write8 #x00100003 #xAB) (gc-write8 #x00100004 #xCD)
  (gc-write16 #x0C000002 #x0000)
  (gc-write16 #x0C000020 #x0000) (gc-write16 #x0C000022 #x0010) ; BASE = 00100000
  (gc-write16 #x0C000024 #xFFE0) (gc-write16 #x0C000026 #x0010) ; END  = 0010FFE0
  (gc-write16 #x0C000038 #x0000) (gc-write16 #x0C00003A #x0010) ; RPTR = 00100000
  (gc-write16 #x0C000034 #x0020) (gc-write16 #x0C000036 #x0010) ; WPTR = 00100020
  (gc-write16 #x0C000030 #x0020) (gc-write16 #x0C000032 #x0000) ; DIST = 32
  (let ((rp-pre (rd-cp32 #x0C000038))
        (tok-pre (gc-read16 #x0C00100E)))
    (gc-write16 #x0C000002 #x0011)                              ; GPReadEnable | GPLinkEnable
    (format t "cp-linked-drain: pre=~8,'0X/~4,'0X post=~8,'0X/~8,'0X/~4,'0X~%"
            rp-pre tok-pre (rd-cp32 #x0C000038) (rd-cp32 #x0C000030) (gc-read16 #x0C00100E)))
  (gc-write16 #x0C000002 #x0000)

  ;; 2. VI_TFBL POFF bit 28 applies to both top and bottom fields (matching hardware & gc_vi_pi)
  (gc-write16 #x0C00201C #x0010) (gc-write16 #x0C00201E #x0000) ; TFBL: POFF=0, FBB=00100000
  (gc-write16 #x0C002024 #x0020) (gc-write16 #x0C002026 #x0000) ; BFBL: FBB=00200000 -> 00200000
  (let ((t1 (vi-xfb-address 0))
        (b1 (vi-xfb-address 1)))
    (gc-write16 #x0C00201C #x1001) (gc-write16 #x0C00201E #x0000) ; TFBL: POFF=1, FBB=00010000 -> 00200000
    (gc-write16 #x0C002024 #x0000) (gc-write16 #x0C002026 #x8000) ; BFBL: FBB=00008000 -> 00100000 (via TFBL POFF=1)
    (format t "vi-poff: c1=~8,'0X/~8,'0X c2=~8,'0X/~8,'0X~%"
            t1 b1 (vi-xfb-address 0) (vi-xfb-address 1)))

  ;; 3. Zero-weight vertical copy filter (BP #x53/#x54 = 0) defaults to center weight 64 (non-black XFB)
  (isa.gx:gx-poke-color *gx* 0 0 #xFFFFFFFF)
  (isa.gx:gx-poke-color *gx* 1 0 #xFFFFFFFF)
  (gc-write32 #x00180000 0)
  (bp-cmd #x49 #x000000)                                        ; src (0, 0)
  (bp-cmd #x4A #x000001)                                        ; 2x1
  (bp-cmd #x4B #x00C000)                                        ; dest = 00180000 >> 5
  (bp-cmd #x4D #x000001)                                        ; stride = 1 (32B)
  (bp-cmd #x4E #x000100)                                        ; yscale = 256
  (bp-cmd #x53 #x000000)                                        ; vfilter k0 = 0
  (bp-cmd #x54 #x000000)                                        ; vfilter k1 = 0
  (bp-cmd #x52 #x004003)                                        ; XFB copy + clamp top/bottom
  (format t "copy-zero-filter: xfb=~8,'0X~%" (gc-read32 #x00180000)))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)
