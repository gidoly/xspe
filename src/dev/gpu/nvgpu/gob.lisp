;;;; gob.lisp - the block linear layout: GOBs, blocks, and the offset of a byte of a surface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/texture/blocklinear.h (gob_x_offset,
;;;; gob_y_offset, bl_gobs_x, bl_block_rows, bl_block_size), src/nx/gpu/gpu.c
;;;; (bl_x, bl_yz, bl_offset), src/nx/gpu/maxwell/gob.h and
;;;; docs/layers/gpu/blocklinear.md ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/textures/decoders.h and decoders.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2025 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The GPU keeps most surfaces in its block linear layout. Its tile is
;;;; the GOB (group of bytes): 64 bytes by 8 rows, 512 bytes. In a GOB,
;;;; the offset of byte X of row Y interleaves their bits:
;;;;
;;;;   offset bit  8 7 6 5 4 3 2 1 0
;;;;   from        x5 y2 y1 x4 y0 x3 x2 x1 x0
;;;;
;;;; so 16 bytes of a row lie next to each other (Eden's SWIZZLE_X_BITS
;;;; 0b100101111 and SWIZZLE_Y_BITS 0b011010000). GOBs make blocks of
;;;; 2^BH GOBs down and 2^BD slices deep (BH and BD 0 to 5: the class
;;;; headers' ONE_GOB to THIRTYTWO_GOBS). In a block, the GOBs go top to
;;;; bottom, then slice by slice. Blocks go across a row of blocks (the
;;;; GOBs across a row of the surface), then down the slab of 2^BD slices,
;;;; then slab after slab. A surface is whole blocks: its width rounds up
;;;; to a GOB, its height to a block.
;;;;
;;;; A byte's offset is the sum of an x part and a (y, z) part, as in
;;;; ScarletNX's bl_x and bl_yz, so that the engines can work out a row's
;;;; base once and add each column's part.
;;;;
;;;; The functions are lane functions (core DEFLANE): their bodies are kept
;;;; as data, so the presenter's detile shader (src/present/detile.lisp) is
;;;; written from MX-BL-OFFSET itself, with no second description of the
;;;; layout.
;;;;
;;;; On the Switch 2 (the T239's GA10F, model ga10f), bits 5 and 6 of the
;;;; offset in a GOB swap ([SCARLETNX] docs/platforms/nx/ounce.md and
;;;; src/nx/gpu/texture/blocklinear.h, g_gob_native; Eden's native_tiling):
;;;;
;;;;   offset bit  8 7 6 5 4 3 2 1 0
;;;;   from        x5 y2 x4 y1 y0 x3 x2 x1 x0
;;;;
;;;; The choice is resolved at transpile time by MX-MODEL-CASE around the
;;;; two DEFLANEs, so *SHADE-LANES* and the detile shader (detile.lisp) take
;;;; the model's own form directly, with no run-time test.

(in-package :dev.gpu.nvgpu)

(defconstant +gob-size-x+ 64)           ; the bytes of a GOB's row
(defconstant +gob-size-y+ 8)            ; its rows
(defconstant +gob-size+ 512)
(defconstant +gob-block-log2-max+ 5)    ; a block is at most 32 GOBs high or deep

(declaim (inline mx-gob-x mx-gob-y))
(mx-model-case
  (:ga10f
   (deflane mx-gob-x (x)
     "where byte X of a GOB's row goes in the T239 GOB (x's bits 0 to 5; bits 5 and 6 swapped from GM20B)"
     (declare (type (unsigned-byte 32) x))
     (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15)))
   (deflane mx-gob-y (y)
     "where row Y of a GOB goes in the T239 GOB (y's bits 0 to 2; bits 5 and 6 swapped from GM20B)"
     (declare (type (unsigned-byte 32) y))
     (logior (ash (logand y 4) 5) (ash (logand y 3) 4))))
  (t
   (deflane mx-gob-x (x)
     "where byte X of a GOB's row goes in the GOB (x's bits 0 to 5)"
     (declare (type (unsigned-byte 32) x))
     (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15)))
   (deflane mx-gob-y (y)
     "where row Y of a GOB goes in the GOB (y's bits 0 to 2)"
     (declare (type (unsigned-byte 32) y))
     (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4)))))

(deflane mx-bl-gobs-x (wb)
  "the GOBs across a row WB bytes wide"
  (declare (type (unsigned-byte 32) wb))
  (ash (+ wb (- +gob-size-x+ 1)) -6))

(deflane mx-bl-block-rows (h bh)
  "the rows of blocks 2^BH GOBs high in a slice H rows high"
  (declare (type (unsigned-byte 32) h bh))
  (ash (+ (ash (+ h (- +gob-size-y+ 1)) -3) (- (ash 1 bh) 1)) (- bh)))

(deflane mx-bl-block-size (bh bd)
  "the bytes of a block 2^BH GOBs high and 2^BD deep"
  (declare (type (unsigned-byte 32) bh bd))
  (ash +gob-size+ (+ bh bd)))

(deflane mx-bl-x (x bh bd)
  "the x part of byte X's offset: its block's column, and its place in its GOB's row"
  (declare (type (unsigned-byte 32) x bh bd))
  (+ (ash (ash x -6) (+ 9 bh bd)) (mx-gob-x x)))

(deflane mx-bl-yz (y z wb h bh bd)
  "the (y, z) part of the offset of row Y of slice Z, in a surface WB bytes wide and H rows high: Z's slab, the row of
   blocks Y's GOB row falls in, the GOB's place in its block (slice Z mod 2^BD, then GOB row mod 2^BH) and the row's
   place in its GOB"
  (declare (type (unsigned-byte 32) y z wb h bh bd))
  (let* ((gy (ash y -3))
         (in-block (ash (+ (ash (logand z (- (ash 1 bd) 1)) bh) (logand gy (- (ash 1 bh) 1))) 9)))
    (declare (type (unsigned-byte 32) gy) (type (unsigned-byte 64) in-block))
    (wrap 64 (+ (* (+ (* (ash z (- bd)) (mx-bl-block-rows h bh)) (ash gy (- bh))) (mx-bl-gobs-x wb)
                   (mx-bl-block-size bh bd))
                in-block (mx-gob-y y)))))

(deflane mx-bl-offset (x y z wb h bh bd)
  "the offset of byte X of row Y of slice Z of a block linear surface WB bytes wide and H rows high, in blocks of
   2^BH GOBs down and 2^BD slices deep"
  (declare (type (unsigned-byte 32) x y z wb h bh bd))
  (wrap 64 (+ (mx-bl-x x bh bd) (mx-bl-yz y z wb h bh bd))))

(defun mx-bl-size (wb h d bh bd)
  "the bytes of a surface WB bytes wide, H rows high and D slices deep: whole blocks, whole slabs"
  (declare (type (unsigned-byte 32) wb h d bh bd))
  (* (mx-bl-gobs-x wb) (mx-bl-block-rows h bh) (mx-bl-block-size bh bd) (ash (+ d (- (ash 1 bd) 1)) (- bd))))
