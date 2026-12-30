;;;; vicgrv.lisp - Tegra VIC NV12/NV21 -> RGBA8/BGRA8 compute shader as a shared grv graph.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral compute graph built through sxgrv.lisp (the same sink as texdecg.lisp), lowering
;;;; cleanly to SPIR-V (grvspv -> spirv-val) and DXIL (grvdxil cs_6_0 -> dxil.dll) as well as raw
;;;; GPU backends. Works identically with GPU-resident NVDEC Vulkan Video NV12 surfaces, FFmpeg
;;;; decoded frames, and pure-Lisp decoded frames.
;;;;
;;;; Parameter block at binding 1 (byte offset = push-constant param 0), words 0..12:
;;;;   0   width         output width in pixels
;;;;   1   height        output height in pixels
;;;;   2   src-y-word    32-bit word offset of NV12 Y plane in binding 1
;;;;   3   src-uv-word   32-bit word offset of NV12 UV plane in binding 1
;;;;   4   dst-word      32-bit word offset of output RGBA8/BGRA8 pixels in binding 1
;;;;   5   y-pitch       Y plane row pitch in bytes
;;;;   6   uv-pitch      UV plane row pitch in bytes
;;;;   7   dst-pitch     output row pitch in bytes (multiple of 4)
;;;;   8   src-bh        source Tegra GOB block height log2 (0..5), or 255 for linear pitch
;;;;   9   dst-bh        destination Tegra GOB block height log2 (0..5), or 255 for linear pitch
;;;;   10  flags         bit 0: 1=BT.709 (0=BT.601)
;;;;                     bit 1: 1=full-range (0=limited 16..235)
;;;;                     bit 2: 1=BGRA8 (0=RGBA8)
;;;;                     bit 3: 1=NV21 V,U (0=NV12 U,V)
;;;;                     bit 4: 1=VIC ConfigStruct 3x4 color matrix + crop/offset mode
;;;;   11  src-max-word  last valid word index in binding 1 (clamps source loads)
;;;;   12  grid-w        dispatch width in invocations (0 for 1D gid.x)
;;;;   13  src-xy0       (when flags bit 4) sx0 | (sy0 << 16)
;;;;   14  dst-xy0       (when flags bit 4) dx0 | (dy0 << 16)
;;;;   15  cfg-word      (when flags bit 4) word offset of 16-word ConfigStruct block in binding 1:
;;;;                       0..11: signed 32-bit matrix coefficients m00..m23 (row-major 3x4)
;;;;                       12:    mat-en | (msh << 8) | (alpha8 << 16)
;;;;                       13:    clo | (chi << 16)
;;;;                       14:    src-y-lim (byte limit for Y plane; >= returns 0)
;;;;                       15:    src-uv-lim (byte limit for UV plane; >= returns 0)
;;;;                       16:    dst-lim (byte limit for destination plane; >= skips store)
;;;;
;;;; Color conversion uses the exact Q16 fixed-point matrices of src/lib/media/yuv.lisp
;;;; (BT.601 / BT.709, limited / full range) when flags bit 4 is 0, or the exact 10-bit signed
;;;; ConfigStruct 3x4 matrix arithmetic of h1x-vic-execute when flags bit 4 is 1, so GPU output
;;;; matches CPU reference bit-for-bit.

(in-package :present)

(defun vicgrv-src-word (widx lim)
  "Load word WIDX from binding 1, clamped to LIM."
  (declare (type u32 widx lim))
  (sxg-param (sxg-node "select" (sxg-node "ult" widx lim) widx lim)))

(defun vicgrv-read-byte (base-word boff lim)
  "Read byte at byte offset BOFF from plane starting at BASE-WORD in binding 1."
  (declare (type u32 base-word boff lim))
  (let* ((widx (sxg-node "add" base-word (sxg-node "shr" boff (sxg-const 2))))
         (word (vicgrv-src-word widx lim))
         (sh (sxg-node "shl" (sxg-node "and" boff (sxg-const 3)) (sxg-const 3))))
    (declare (type u32 widx word sh))
    (sxg-node "and" (sxg-node "shr" word sh) (sxg-const #xFF))))

(defun vicgrv-gob-offset (x y pitch bh)
  "Tegra GM20B 2D block-linear byte offset for (X, Y) with row pitch PITCH and block height log2 BH.
   When BH == 255, returns linear pitch offset Y * PITCH + X."
  (declare (type u32 x y pitch bh))
  (let* ((lin (sxg-node "add" (sxg-node "mul" y pitch) x))
         (is-lin (sxg-node "eq" bh (sxg-const 255)))
         ;; Clamp shift amount to 0..5 so block-linear math stays defined even when bh == 255
         (bhc (sxg-node "select" is-lin (sxg-const 0) (sxg-node "and" bh (sxg-const 7))))
         (gx (sxg-node "or"
                       (sxg-node "shl" (sxg-node "and" x (sxg-const 32)) (sxg-const 3))
                       (sxg-node "or"
                                 (sxg-node "shl" (sxg-node "and" x (sxg-const 16)) (sxg-const 1))
                                 (sxg-node "and" x (sxg-const 15)))))
         (gy-in (sxg-node "or"
                          (sxg-node "shl" (sxg-node "shr" (sxg-node "and" y (sxg-const 7)) (sxg-const 1)) (sxg-const 6))
                          (sxg-node "shl" (sxg-node "and" y (sxg-const 1)) (sxg-const 4))))
         (bx (sxg-node "add" (sxg-node "shl" (sxg-node "shr" x (sxg-const 6))
                                       (sxg-node "add" (sxg-const 9) bhc))
                       gx))
         (gy (sxg-node "shr" y (sxg-const 3)))
         (gobs-x (sxg-node "shr" (sxg-node "add" pitch (sxg-const 63)) (sxg-const 6)))
         (blk-bytes (sxg-node "shl" (sxg-const 512) bhc))
         (bh-mask (sxg-node "sub" (sxg-node "shl" (sxg-const 1) bhc) (sxg-const 1)))
         (in-blk (sxg-node "shl" (sxg-node "and" gy bh-mask) (sxg-const 9)))
         (blk-row (sxg-node "mul" (sxg-node "mul" (sxg-node "shr" gy bhc) gobs-x) blk-bytes))
         (bl (sxg-node "add" (sxg-node "add" bx blk-row) (sxg-node "add" in-blk gy-in))))
    (declare (type u32 lin is-lin bhc gx gy-in bx gy gobs-x blk-bytes bh-mask in-blk blk-row bl))
    (sxg-node "select" is-lin lin bl)))

(defun vicgrv-clamp-u8 (v)
  "Clamp signed 32-bit node V to [0, 255]."
  (declare (type u32 v))
  (let* ((lo (sxg-node "select" (sxg-node "slt" v (sxg-const 0)) (sxg-const 0) v)))
    (declare (type u32 lo))
    (sxg-node "select" (sxg-node "slt" (sxg-const 255) lo) (sxg-const 255) lo)))

(defun vicgrv-store (dst-word off v)
  "Store 32-bit pixel word V at binding 1 word (DST-WORD + OFF)."
  (declare (type u32 dst-word off v))
  (sxg-store 1 (sxg-node "add" (sxg-node "param" :imm 0)
                         (sxg-node "shl" (sxg-node "add" dst-word off) (sxg-const 2)))
             v))

(defun vicgrv-mat-chan (q0 q1 q2 c0 c1 c2 c3 msh clo chi)
  "Evaluate one VIC ConfigStruct 3x4 matrix channel in exact signed 32-bit integer math -> u8 node."
  (declare (type u32 q0 q1 q2 c0 c1 c2 c3 msh clo chi))
  (let* ((sum (sxg-node "add"
                        (sxg-node "add" (sxg-node "mul" q0 c0) (sxg-node "mul" q1 c1))
                        (sxg-node "mul" q2 c2)))
         (v (sxg-node "asr" (sxg-node "add" (sxg-node "asr" sum msh) c3) (sxg-const 8)))
         (lo (sxg-node "select" (sxg-node "slt" v clo) clo v))
         (cv (sxg-node "select" (sxg-node "slt" chi lo) chi lo))
         (out (sxg-node "shr" cv (sxg-const 2))))
    (declare (type u32 sum v lo cv out))
    (sxg-node "select" (sxg-node "ult" (sxg-const 255) out) (sxg-const 255) out)))

(defun vicgrv-body ()
  "Build the shared grv compute graph for VIC NV12/NV21 -> RGBA8/BGRA8 conversion -> 1."
  (sxg-begin)
  (let* ((w (sxg-param (sxg-const 0)))
         (h (sxg-param (sxg-const 1)))
         (grid-w (sxg-param (sxg-const 12)))
         (tidx (sxg-node "add" (sxg-gid 0) (sxg-node "mul" (sxg-gid 1) grid-w)))
         (total (sxg-node "mul" w h))
         (m (sxg-when-begin (sxg-node "ult" tidx total))))
    (declare (type u32 w h grid-w tidx total m))
    (let* ((px (sxg-node "urem" tidx w))
           (py (sxg-node "udiv" tidx w))
           (src-y-w (sxg-param (sxg-const 2)))
           (src-uv-w (sxg-param (sxg-const 3)))
           (dst-w (sxg-param (sxg-const 4)))
           (y-pitch (sxg-param (sxg-const 5)))
           (uv-pitch (sxg-param (sxg-const 6)))
           (dst-pitch (sxg-param (sxg-const 7)))
           (src-bh (sxg-param (sxg-const 8)))
           (dst-bh (sxg-param (sxg-const 9)))
           (flags (sxg-param (sxg-const 10)))
           (lim (sxg-param (sxg-const 11)))
           (is-cfg (sxg-node "ne" (sxg-node "and" flags (sxg-const 16)) (sxg-const 0)))
           ;; Extended VIC ConfigStruct header words 13..15 (clamped to lim so legacy 13-word callers stay in bounds)
           (src-xy0 (vicgrv-src-word (sxg-const 13) lim))
           (dst-xy0 (vicgrv-src-word (sxg-const 14) lim))
           (cfg-w (vicgrv-src-word (sxg-const 15) lim))
           (sx0 (sxg-node "select" is-cfg (sxg-node "and" src-xy0 (sxg-const #xFFFF)) (sxg-const 0)))
           (sy0 (sxg-node "select" is-cfg (sxg-node "shr" src-xy0 (sxg-const 16)) (sxg-const 0)))
           (dx0 (sxg-node "select" is-cfg (sxg-node "and" dst-xy0 (sxg-const #xFFFF)) (sxg-const 0)))
           (dy0 (sxg-node "select" is-cfg (sxg-node "shr" dst-xy0 (sxg-const 16)) (sxg-const 0)))
           (sx (sxg-node "add" px sx0))
           (sy (sxg-node "add" py sy0))
           (dx (sxg-node "add" px dx0))
           (dy (sxg-node "add" py dy0))
           (y-lim (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 14)) lim))
           (uv-lim (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 15)) lim))
           (dst-lim (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 16)) lim))
           ;; Sample Y at (sx, sy) and UV pair at ((sx >> 1) * 2, sy >> 1)
           (y-off (vicgrv-gob-offset sx sy y-pitch src-bh))
           (cx (sxg-node "and" sx (sxg-const #xFFFFFFFE)))
           (cy (sxg-node "shr" sy (sxg-const 1)))
           (u-off (vicgrv-gob-offset cx cy uv-pitch src-bh))
           (v-off (vicgrv-gob-offset (sxg-node "add" cx (sxg-const 1)) cy uv-pitch src-bh))
           (y8-raw (vicgrv-read-byte src-y-w y-off lim))
           (c0-raw (vicgrv-read-byte src-uv-w u-off lim))
           (c1-raw (vicgrv-read-byte src-uv-w v-off lim))
           (y8 (sxg-node "select" is-cfg
                         (sxg-node "select" (sxg-node "ult" y-off y-lim) y8-raw (sxg-const 0))
                         y8-raw))
           (c0 (sxg-node "select" is-cfg
                         (sxg-node "select" (sxg-node "ult" u-off uv-lim) c0-raw (sxg-const 0))
                         c0-raw))
           (c1 (sxg-node "select" is-cfg
                         (sxg-node "select" (sxg-node "ult" v-off uv-lim) c1-raw (sxg-const 0))
                         c1-raw))
           (swap-uv (sxg-node "ne" (sxg-node "and" flags (sxg-const 8)) (sxg-const 0)))
           (u8 (sxg-node "select" swap-uv c1 c0))
           (v8 (sxg-node "select" swap-uv c0 c1))
           ;; Path A (flags bit 4 == 0): Q16 matrix coefficients matching src/lib/media/yuv.lisp
           (is-709 (sxg-node "ne" (sxg-node "and" flags (sxg-const 1)) (sxg-const 0)))
           (is-full (sxg-node "ne" (sxg-node "and" flags (sxg-const 2)) (sxg-const 0)))
           (cy-c (sxg-node "select" is-full (sxg-const 65536) (sxg-const 76309)))
           (yoff-c (sxg-node "select" is-full (sxg-const 0) (sxg-const 16)))
           (crv-601 (sxg-node "select" is-full (sxg-const 91881) (sxg-const 104597)))
           (crv-709 (sxg-node "select" is-full (sxg-const 103206) (sxg-const 117489)))
           (crv (sxg-node "select" is-709 crv-709 crv-601))
           (cgu-601 (sxg-node "select" is-full (sxg-const 22554) (sxg-const 25675)))
           (cgu-709 (sxg-node "select" is-full (sxg-const 12276) (sxg-const 13975)))
           (cgu (sxg-node "select" is-709 cgu-709 cgu-601))
           (cgv-601 (sxg-node "select" is-full (sxg-const 46802) (sxg-const 53279)))
           (cgv-709 (sxg-node "select" is-full (sxg-const 30679) (sxg-const 34925)))
           (cgv (sxg-node "select" is-709 cgv-709 cgv-601))
           (cbu-601 (sxg-node "select" is-full (sxg-const 116130) (sxg-const 132201)))
           (cbu-709 (sxg-node "select" is-full (sxg-const 121609) (sxg-const 138438)))
           (cbu (sxg-node "select" is-709 cbu-709 cbu-601))
           (yv (sxg-node "add" (sxg-node "mul" cy-c (sxg-node "sub" y8 yoff-c)) (sxg-const 32768)))
           (du (sxg-node "sub" u8 (sxg-const 128)))
           (dv (sxg-node "sub" v8 (sxg-const 128)))
           (r-q16 (vicgrv-clamp-u8 (sxg-node "asr" (sxg-node "add" yv (sxg-node "mul" crv dv)) (sxg-const 16))))
           (g-q16 (vicgrv-clamp-u8 (sxg-node "asr" (sxg-node "sub" (sxg-node "sub" yv (sxg-node "mul" cgu du))
                                                                   (sxg-node "mul" cgv dv))
                                             (sxg-const 16))))
           (b-q16 (vicgrv-clamp-u8 (sxg-node "asr" (sxg-node "add" yv (sxg-node "mul" cbu du)) (sxg-const 16))))
           ;; Path B (flags bit 4 == 1): exact VIC ConfigStruct 3x4 color matrix + clamp + alpha
           (cfg12 (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 12)) lim))
           (cfg13 (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 13)) lim))
           (mat-en (sxg-node "ne" (sxg-node "and" cfg12 (sxg-const 1)) (sxg-const 0)))
           (msh (sxg-node "and" (sxg-node "shr" cfg12 (sxg-const 8)) (sxg-const 15)))
           (alpha8 (sxg-node "and" (sxg-node "shr" cfg12 (sxg-const 16)) (sxg-const #xFF)))
           (clo (sxg-node "and" cfg13 (sxg-const #xFFFF)))
           (chi (sxg-node "shr" cfg13 (sxg-const 16)))
           (q0 (sxg-node "shl" y8 (sxg-const 2)))
           (q1 (sxg-node "shl" u8 (sxg-const 2)))
           (q2 (sxg-node "shl" v8 (sxg-const 2)))
           (r-mat (vicgrv-mat-chan q0 q1 q2
                                   (vicgrv-src-word cfg-w lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 1)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 2)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 3)) lim)
                                   msh clo chi))
           (g-mat (vicgrv-mat-chan q0 q1 q2
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 4)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 5)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 6)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 7)) lim)
                                   msh clo chi))
           (b-mat (vicgrv-mat-chan q0 q1 q2
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 8)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 9)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 10)) lim)
                                   (vicgrv-src-word (sxg-node "add" cfg-w (sxg-const 11)) lim)
                                   msh clo chi))
           (r-cfg (sxg-node "select" mat-en r-mat y8))
           (g-cfg (sxg-node "select" mat-en g-mat u8))
           (b-cfg (sxg-node "select" mat-en b-mat v8))
           (r (sxg-node "select" is-cfg r-cfg r-q16))
           (g (sxg-node "select" is-cfg g-cfg g-q16))
           (b (sxg-node "select" is-cfg b-cfg b-q16))
           (a (sxg-node "select" is-cfg alpha8 (sxg-const #xFF)))
           (swap-rb (sxg-node "ne" (sxg-node "and" flags (sxg-const 4)) (sxg-const 0)))
           (b0 (sxg-node "select" swap-rb b r))
           (b2 (sxg-node "select" swap-rb r b))
           (rgba (sxg-node "or"
                           (sxg-node "or" b0 (sxg-node "shl" g (sxg-const 8)))
                           (sxg-node "or" (sxg-node "shl" b2 (sxg-const 16))
                                     (sxg-node "shl" a (sxg-const 24)))))
           (dst-boff (vicgrv-gob-offset (sxg-node "shl" dx (sxg-const 2)) dy dst-pitch dst-bh)))
      (declare (type u32 px py src-y-w src-uv-w dst-w y-pitch uv-pitch dst-pitch src-bh dst-bh flags lim
                     is-cfg src-xy0 dst-xy0 cfg-w sx0 sy0 dx0 dy0 sx sy dx dy y-lim uv-lim dst-lim
                     y-off cx cy u-off v-off y8-raw c0-raw c1-raw y8 c0 c1 swap-uv u8 v8
                     is-709 is-full cy-c yoff-c crv-601 crv-709 crv cgu-601 cgu-709 cgu
                     cgv-601 cgv-709 cgv cbu-601 cbu-709 cbu yv du dv r-q16 g-q16 b-q16
                     cfg12 cfg13 mat-en msh alpha8 clo chi q0 q1 q2 r-mat g-mat b-mat
                     r-cfg g-cfg b-cfg r g b a swap-rb b0 b2 rgba dst-boff))
      (let* ((dst-lim-eff (sxg-node "select" is-cfg dst-lim (sxg-const #xFFFFFFFF)))
             (dm (sxg-when-begin (sxg-node "ult" (sxg-node "add" dst-boff (sxg-const 3)) dst-lim-eff))))
        (declare (type u32 dst-lim-eff dm))
        (vicgrv-store dst-w (sxg-node "shr" dst-boff (sxg-const 2)) rgba)
        (sxg-when-end dm)))
    (sxg-when-end m))
  (sxg-end)
  1)
