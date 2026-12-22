;;;; wii_hle_batch15.lisp - Wii/GC Batch 15: GX half-scale depth copy coords, u32 address wrap in copy-xfb/copy-store-texel/gx-texture-hash/cmpr-texel/tex-texel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)

;; 1. isa.gx::copy-texture with HALF=1 (BP 52h bit 9) and depth=1 (BP 43h = 3) must scale Z coordinates by 2.
(let ((g *gx*))
  (setf (aref (isa.gx:fl-bp g) #x43) 3
        (aref (isa.gx:fl-bp g) #x52) (logior (ash 6 4) (ash 1 9))
        (aref (isa.gx:fl-depth g) 1) #x111111
        (aref (isa.gx:fl-depth g) 2) #x223344)
  (isa.gx::copy-texture g 0 0 4 2 #x00001000 1)
  (format t "copy-tex-half-z: ~2,'0X ~2,'0X ~2,'0X ~2,'0X~%"
          (gc-read8 #x1002) (gc-read8 #x1003) (gc-read8 #x1022) (gc-read8 #x1023)))

;; 2. isa.gx::copy-xfb must wrap dest + row/col/byte offsets to u32 without violating gx-write8's u32 contract.
(let ((g *gx*)
      (before (isa.gx:gx-gap-count *gx* isa.gx:+gap-memory+)))
  (gc-write8 #x00000000 0)
  (gc-write8 #x00000001 0)
  (isa.gx::copy-xfb g 0 0 2 1 #xFFFFFFFE 1)
  (format t "copy-xfb-wrap: delta ~D ~2,'0X ~2,'0X~%"
          (- (isa.gx:gx-gap-count g isa.gx:+gap-memory+) before)
          (gc-read8 #x00000000) (gc-read8 #x00000001)))

;; 3. isa.gx::copy-store-texel / copy-texel-at must wrap u32 offsets around #xFFFFFFFF.
(let ((g *gx*)
      (before (isa.gx:gx-gap-count *gx* isa.gx:+gap-memory+)))
  (gc-write8 #x0000001E 0)
  (gc-write8 #x0000001F 0)
  (isa.gx::copy-store-texel g 32 #xFFFFFFFE 1 0 0 #xAABBCCDD)
  (format t "copy-store-wrap: delta ~D ~2,'0X ~2,'0X~%"
          (- (isa.gx:gx-gap-count g isa.gx:+gap-memory+) before)
          (gc-read8 #x0000001E) (gc-read8 #x0000001F)))

;; 4. isa.gx:gx-texture-hash must wrap address + i to u32.
(let ((g *gx*)
      (before (isa.gx:gx-gap-count *gx* isa.gx:+gap-memory+)))
  (gc-write8 #x00000000 #x5A)
  (isa.gx:gx-texture-hash g #xFFFFFFFE 3 0 1)
  (format t "tex-hash-wrap: delta ~D~%"
          (- (isa.gx:gx-gap-count g isa.gx:+gap-memory+) before)))

;; 5. isa.gx::cmpr-texel and isa.gx::tex-texel (RGBA8) must wrap base + offsets to u32.
(let ((g *gx*)
      (b0 (isa.gx:gx-gap-count *gx* isa.gx:+gap-memory+)))
  (isa.gx::cmpr-texel g #xFFFFFFFE 0 0 8)
  (let ((d-cmpr (- (isa.gx:gx-gap-count g isa.gx:+gap-memory+) b0))
        (b1 (isa.gx:gx-gap-count g isa.gx:+gap-memory+)))
    (isa.gx::tex-texel g 6 #xFFFFFFFE 8 0 0 0)
    (format t "tex-read-wrap: cmpr ~D rgba8 ~D~%"
            d-cmpr (- (isa.gx:gx-gap-count g isa.gx:+gap-memory+) b1))))

(format t "hle-batch15: unmapped ~D~%" *gc-unmapped*)
