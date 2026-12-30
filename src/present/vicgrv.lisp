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

(defun vicgrv-mat-chan10 (q0 q1 q2 c0 c1 c2 c3 msh clo chi)
  "Evaluate one VIC ConfigStruct 3x4 matrix channel in exact signed 32-bit integer math -> 10-bit u32 node."
  (declare (type u32 q0 q1 q2 c0 c1 c2 c3 msh clo chi))
  (let* ((sum (sxg-node "add"
                        (sxg-node "add" (sxg-node "mul" q0 c0) (sxg-node "mul" q1 c1))
                        (sxg-node "mul" q2 c2)))
         (v (sxg-node "asr" (sxg-node "add" (sxg-node "asr" sum msh) c3) (sxg-const 8)))
         (lo (sxg-node "select" (sxg-node "slt" v clo) clo v))
         (cv (sxg-node "select" (sxg-node "slt" chi lo) chi lo)))
    (declare (type u32 sum v lo cv))
    (sxg-node "and" cv (sxg-const 1023))))

(defun vicgrv-u10-to-u8 (v)
  "Convert 10-bit VIC channel V to clamped 8-bit u32 node (matches vic-plane-wr / vic-pack-rgba)."
  (declare (type u32 v))
  (let ((s (sxg-node "shr" v (sxg-const 2))))
    (declare (type u32 s))
    (sxg-node "select" (sxg-node "ult" (sxg-const 255) s) (sxg-const 255) s)))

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

;;; ---- Multi-slot (0..7) scaled/cropped/alpha-blended VIC compositor + NV12/YUV420 output ----
;;;
;;; Header at binding 1 words 0..19 (padded to 24 words = 96B):
;;;   0   tx0          left X (exact for RGBA; rounded down to multiple of 4 for YUV quads)
;;;   1   ty0          top Y
;;;   2   w            dispatch width (tx1 - tx0 for RGBA; quad count w4 for YUV)
;;;   3   h            dispatch height (ty1 - ty0)
;;;   4   dst-y-w      32-bit word offset of dst RGBA or dst Y plane in binding 1
;;;   5   dst-uv-w     32-bit word offset of dst UV plane in binding 1 (0 for RGBA)
;;;   6   dst-y-pitch  dst RGBA / Y row pitch in bytes
;;;   7   dst-uv-pitch dst UV row pitch in bytes
;;;   8   dst-bh       dst Tegra GOB block height log2 (0..5), or 255 for linear pitch
;;;   9   flags        bit 2: 1=BGRA8 (0=RGBA8), bit 3: 1=NV21 V,U (0=NV12 U,V)
;;;   10  lim          last valid word index in binding 1 (clamps loads)
;;;   11  grid-w       dispatch width in invocations (0 for 1D gid.x)
;;;   12  n-slots      active slot count (0..8)
;;;   13  slots-w      32-bit word offset of slot descriptor array in binding 1
;;;   14  dst-y-lim    byte limit for dst RGBA / dst Y plane (>= skips store)
;;;   15  dst-uv-lim   byte limit for dst UV plane (>= skips store)
;;;   16  bg01         bg0 (10-bit) | (bg1 << 16)
;;;   17  bg23         bg2 (10-bit) | (bg3 << 16)
;;;   18  tx1          exact right X (for YUV partial edge-quad preservation)
;;;   19  tx0-exact    exact left X (for YUV partial edge-quad preservation)
;;;
;;; Each slot descriptor at slots-w + s * 24 (24 words = 96B):
;;;   0   dx0 | (dy0 << 16)
;;;   1   dw  | (dh  << 16)
;;;   2   sx0 | (sy0 << 16)
;;;   3   sw  | (sh  << 16)
;;;   4   src-y-w
;;;   5   src-uv-w
;;;   6   y-pitch
;;;   7   uv-pitch
;;;   8   src-bh | (vu << 8) | (mat-en << 9) | (msh << 12) | (blend << 16)
;;;   9   alpha10 | (clo << 10) | (chi << 20)
;;;   10  y-lim
;;;   11  uv-lim
;;;   12..23  m00..m23 (signed 32-bit row-major 3x4 matrix)

(defun vicgrv-blend-chan (src dst a8 inv)
  "Source-over alpha blend for one 10-bit channel: (src * a8 + dst * inv + 127) / 255."
  (declare (type u32 src dst a8 inv))
  (sxg-node "udiv"
            (sxg-node "add"
                      (sxg-node "add" (sxg-node "mul" src a8) (sxg-node "mul" dst inv))
                      (sxg-const 127))
            (sxg-const 255)))

(defun vicgrv-eval-slots (dx dy n-slots slots-w bg0 bg1 bg2 bg3 lim)
  "Evaluate background clear + slots 0..N-SLOTS-1 at output (DX, DY) -> (values p0 p1 p2 p3) (10-bit nodes)."
  (declare (type u32 dx dy n-slots slots-w bg0 bg1 bg2 bg3 lim))
  (let ((has-sl (sxg-if-begin (sxg-node "ne" n-slots (sxg-const 0)))))
    (declare (type u32 has-sl))
    ;; Then arm: iterate s = 0 .. n-slots - 1 carrying (s, p0, p1, p2, p3)
    (setf (aref *sxg-vals* 0) (sxg-const 0)
          (aref *sxg-vals* 1) bg0
          (aref *sxg-vals* 2) bg1
          (aref *sxg-vals* 3) bg2
          (aref *sxg-vals* 4) bg3)
    (dotimes (k 5) (setf (aref *sxg-vtys* k) isel::+grv-u32+))
    (let* ((lp (sxg-loop-begin 5))
           (s (aref *sxg-vals* 0))
           (p0 (aref *sxg-vals* 1))
           (p1 (aref *sxg-vals* 2))
           (p2 (aref *sxg-vals* 3))
           (p3 (aref *sxg-vals* 4))
           (sb (sxg-node "add" slots-w (sxg-node "mul" s (sxg-const 24))))
           (dxy (vicgrv-src-word sb lim))
           (dwh (vicgrv-src-word (sxg-node "add" sb (sxg-const 1)) lim))
           (dx0 (sxg-node "and" dxy (sxg-const #xFFFF)))
           (dy0 (sxg-node "shr" dxy (sxg-const 16)))
           (dw (sxg-node "and" dwh (sxg-const #xFFFF)))
           (dh (sxg-node "shr" dwh (sxg-const 16)))
           (lx (sxg-node "sub" dx dx0))
           (ly (sxg-node "sub" dy dy0))
           (in-x (sxg-node "band" (sxg-node "bnot" (sxg-node "ult" dx dx0)) (sxg-node "ult" lx dw)))
           (in-y (sxg-node "band" (sxg-node "bnot" (sxg-node "ult" dy dy0)) (sxg-node "ult" ly dh)))
           (hit (sxg-if-begin (sxg-node "band" in-x in-y))))
      (declare (type u32 lp s p0 p1 p2 p3 sb dxy dwh dx0 dy0 dw dh lx ly in-x in-y hit))
      ;; Inside slot rect: sample (with optional scaling), apply 3x4 matrix, optional alpha blend
      (let* ((sxy (vicgrv-src-word (sxg-node "add" sb (sxg-const 2)) lim))
             (swh (vicgrv-src-word (sxg-node "add" sb (sxg-const 3)) lim))
             (sx0 (sxg-node "and" sxy (sxg-const #xFFFF)))
             (sy0 (sxg-node "shr" sxy (sxg-const 16)))
             (sw (sxg-node "and" swh (sxg-const #xFFFF)))
             (sh (sxg-node "shr" swh (sxg-const 16)))
             (sx-sc (sxg-node "udiv" (sxg-node "mul" lx sw) dw))
             (sy-sc (sxg-node "udiv" (sxg-node "mul" ly sh) dh))
             (sx (sxg-node "add" sx0 (sxg-node "select" (sxg-node "eq" sw dw) lx sx-sc)))
             (sy (sxg-node "add" sy0 (sxg-node "select" (sxg-node "eq" sh dh) ly sy-sc)))
             (sy-w (vicgrv-src-word (sxg-node "add" sb (sxg-const 4)) lim))
             (suv-w (vicgrv-src-word (sxg-node "add" sb (sxg-const 5)) lim))
             (yp (vicgrv-src-word (sxg-node "add" sb (sxg-const 6)) lim))
             (uvp (vicgrv-src-word (sxg-node "add" sb (sxg-const 7)) lim))
             (meta (vicgrv-src-word (sxg-node "add" sb (sxg-const 8)) lim))
             (ca (vicgrv-src-word (sxg-node "add" sb (sxg-const 9)) lim))
             (y-lim (vicgrv-src-word (sxg-node "add" sb (sxg-const 10)) lim))
             (uv-lim (vicgrv-src-word (sxg-node "add" sb (sxg-const 11)) lim))
             (sbh (sxg-node "and" meta (sxg-const #xFF)))
             (vu (sxg-node "ne" (sxg-node "and" meta (sxg-const #x100)) (sxg-const 0)))
             (mat-en (sxg-node "ne" (sxg-node "and" meta (sxg-const #x200)) (sxg-const 0)))
             (msh (sxg-node "and" (sxg-node "shr" meta (sxg-const 12)) (sxg-const 15)))
             (blend (sxg-node "ne" (sxg-node "and" meta (sxg-const #x10000)) (sxg-const 0)))
             (alpha10 (sxg-node "and" ca (sxg-const 1023)))
             (clo (sxg-node "and" (sxg-node "shr" ca (sxg-const 10)) (sxg-const 1023)))
             (chi (sxg-node "and" (sxg-node "shr" ca (sxg-const 20)) (sxg-const 1023)))
             (y-off (vicgrv-gob-offset sx sy yp sbh))
             (cx (sxg-node "and" sx (sxg-const #xFFFFFFFE)))
             (cy (sxg-node "shr" sy (sxg-const 1)))
             (u-off (vicgrv-gob-offset cx cy uvp sbh))
             (v-off (vicgrv-gob-offset (sxg-node "add" cx (sxg-const 1)) cy uvp sbh))
             (y8 (sxg-node "select" (sxg-node "ult" y-off y-lim)
                           (vicgrv-read-byte sy-w y-off lim) (sxg-const 0)))
             (c0 (sxg-node "select" (sxg-node "ult" u-off uv-lim)
                           (vicgrv-read-byte suv-w u-off lim) (sxg-const 0)))
             (c1 (sxg-node "select" (sxg-node "ult" v-off uv-lim)
                           (vicgrv-read-byte suv-w v-off lim) (sxg-const 0)))
             (u8 (sxg-node "select" vu c1 c0))
             (v8 (sxg-node "select" vu c0 c1))
             (q0 (sxg-node "shl" y8 (sxg-const 2)))
             (q1 (sxg-node "shl" u8 (sxg-const 2)))
             (q2 (sxg-node "shl" v8 (sxg-const 2)))
             (r0 (vicgrv-mat-chan10 q0 q1 q2
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 12)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 13)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 14)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 15)) lim)
                                    msh clo chi))
             (r1 (vicgrv-mat-chan10 q0 q1 q2
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 16)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 17)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 18)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 19)) lim)
                                    msh clo chi))
             (r2 (vicgrv-mat-chan10 q0 q1 q2
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 20)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 21)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 22)) lim)
                                    (vicgrv-src-word (sxg-node "add" sb (sxg-const 23)) lim)
                                    msh clo chi))
             (sr0 (sxg-node "select" mat-en r0 q0))
             (sr1 (sxg-node "select" mat-en r1 q1))
             (sr2 (sxg-node "select" mat-en r2 q2))
             (a8 (vicgrv-u10-to-u8 alpha10))
             (inv (sxg-node "sub" (sxg-const 255) a8))
             (b0 (vicgrv-blend-chan sr0 p0 a8 inv))
             (b1 (vicgrv-blend-chan sr1 p1 a8 inv))
             (b2 (vicgrv-blend-chan sr2 p2 a8 inv))
             (ba-raw (sxg-node "add" alpha10
                               (sxg-node "udiv" (sxg-node "add" (sxg-node "mul" p3 inv) (sxg-const 127))
                                         (sxg-const 255))))
             (b3 (sxg-node "select" (sxg-node "ult" (sxg-const 1023) ba-raw) (sxg-const 1023) ba-raw)))
        (declare (type u32 sxy swh sx0 sy0 sw sh sx-sc sy-sc sx sy sy-w suv-w yp uvp meta ca y-lim uv-lim
                       sbh vu mat-en msh blend alpha10 clo chi y-off cx cy u-off v-off y8 c0 c1 u8 v8
                       q0 q1 q2 r0 r1 r2 sr0 sr1 sr2 a8 inv b0 b1 b2 ba-raw b3))
        (setf (aref *sxg-vals* 0) (sxg-node "select" blend b0 sr0)
              (aref *sxg-vals* 1) (sxg-node "select" blend b1 sr1)
              (aref *sxg-vals* 2) (sxg-node "select" blend b2 sr2)
              (aref *sxg-vals* 3) (sxg-node "select" blend b3 alpha10))
        (dotimes (k 4) (setf (aref *sxg-vtys* k) isel::+grv-u32+)))
      (sxg-if-else hit 4)
      (setf (aref *sxg-vals* 0) p0
            (aref *sxg-vals* 1) p1
            (aref *sxg-vals* 2) p2
            (aref *sxg-vals* 3) p3)
      (dotimes (k 4) (setf (aref *sxg-vtys* k) isel::+grv-u32+))
      (sxg-if-end hit 4)
      (let ((np0 (aref *sxg-vals* 0))
            (np1 (aref *sxg-vals* 1))
            (np2 (aref *sxg-vals* 2))
            (np3 (aref *sxg-vals* 3))
            (s1 (sxg-node "add" s (sxg-const 1))))
        (declare (type u32 np0 np1 np2 np3 s1))
        (setf (aref *sxg-vals* 0) s1
              (aref *sxg-vals* 1) np0
              (aref *sxg-vals* 2) np1
              (aref *sxg-vals* 3) np2
              (aref *sxg-vals* 4) np3)
        (dotimes (k 5) (setf (aref *sxg-vtys* k) isel::+grv-u32+))
        (sxg-loop-end lp 5 (sxg-node "ult" s1 n-slots))))
    ;; Stage loop results (p0..p3 are in *sxg-vals* 1..4)
    (let ((lp0 (aref *sxg-vals* 1))
          (lp1 (aref *sxg-vals* 2))
          (lp2 (aref *sxg-vals* 3))
          (lp3 (aref *sxg-vals* 4)))
      (declare (type u32 lp0 lp1 lp2 lp3))
      (setf (aref *sxg-vals* 0) lp0
            (aref *sxg-vals* 1) lp1
            (aref *sxg-vals* 2) lp2
            (aref *sxg-vals* 3) lp3)
      (dotimes (k 4) (setf (aref *sxg-vtys* k) isel::+grv-u32+)))
    (sxg-if-else has-sl 4)
    ;; Else arm (n-slots == 0): background clear only
    (setf (aref *sxg-vals* 0) bg0
          (aref *sxg-vals* 1) bg1
          (aref *sxg-vals* 2) bg2
          (aref *sxg-vals* 3) bg3)
    (dotimes (k 4) (setf (aref *sxg-vtys* k) isel::+grv-u32+))
    (sxg-if-end has-sl 4)
    (values (aref *sxg-vals* 0) (aref *sxg-vals* 1) (aref *sxg-vals* 2) (aref *sxg-vals* 3))))

(defun vicgrv-multi-body ()
  "Build shared grv compute graph for multi-slot (0..7) scaled/cropped/blended VIC -> RGBA8/BGRA8 -> 1."
  (sxg-begin)
  (let* ((tx0 (sxg-param (sxg-const 0)))
         (ty0 (sxg-param (sxg-const 1)))
         (w (sxg-param (sxg-const 2)))
         (h (sxg-param (sxg-const 3)))
         (dst-w (sxg-param (sxg-const 4)))
         (dst-pitch (sxg-param (sxg-const 6)))
         (dst-bh (sxg-param (sxg-const 8)))
         (flags (sxg-param (sxg-const 9)))
         (lim (sxg-param (sxg-const 10)))
         (grid-w (sxg-param (sxg-const 11)))
         (n-slots (sxg-param (sxg-const 12)))
         (slots-w (sxg-param (sxg-const 13)))
         (dst-lim (sxg-param (sxg-const 14)))
         (bg01 (sxg-param (sxg-const 16)))
         (bg23 (sxg-param (sxg-const 17)))
         (tidx (sxg-node "add" (sxg-gid 0) (sxg-node "mul" (sxg-gid 1) grid-w)))
         (total (sxg-node "mul" w h))
         (m (sxg-when-begin (sxg-node "ult" tidx total))))
    (declare (type u32 tx0 ty0 w h dst-w dst-pitch dst-bh flags lim grid-w n-slots slots-w dst-lim
                   bg01 bg23 tidx total m))
    (let* ((dx (sxg-node "add" tx0 (sxg-node "urem" tidx w)))
           (dy (sxg-node "add" ty0 (sxg-node "udiv" tidx w)))
           (bg0 (sxg-node "and" bg01 (sxg-const 1023)))
           (bg1 (sxg-node "and" (sxg-node "shr" bg01 (sxg-const 16)) (sxg-const 1023)))
           (bg2 (sxg-node "and" bg23 (sxg-const 1023)))
           (bg3 (sxg-node "and" (sxg-node "shr" bg23 (sxg-const 16)) (sxg-const 1023))))
      (declare (type u32 dx dy bg0 bg1 bg2 bg3))
      (multiple-value-bind (p0 p1 p2 p3)
          (vicgrv-eval-slots dx dy n-slots slots-w bg0 bg1 bg2 bg3 lim)
        (declare (type u32 p0 p1 p2 p3))
        (let* ((r (vicgrv-u10-to-u8 p0))
               (g (vicgrv-u10-to-u8 p1))
               (b (vicgrv-u10-to-u8 p2))
               (a (vicgrv-u10-to-u8 p3))
               (swap-rb (sxg-node "ne" (sxg-node "and" flags (sxg-const 4)) (sxg-const 0)))
               (b0 (sxg-node "select" swap-rb b r))
               (b2 (sxg-node "select" swap-rb r b))
               (rgba (sxg-node "or"
                               (sxg-node "or" b0 (sxg-node "shl" g (sxg-const 8)))
                               (sxg-node "or" (sxg-node "shl" b2 (sxg-const 16))
                                         (sxg-node "shl" a (sxg-const 24)))))
               (dst-boff (vicgrv-gob-offset (sxg-node "shl" dx (sxg-const 2)) dy dst-pitch dst-bh))
               (dm (sxg-when-begin (sxg-node "ult" (sxg-node "add" dst-boff (sxg-const 3)) dst-lim))))
          (declare (type u32 r g b a swap-rb b0 b2 rgba dst-boff dm))
          (vicgrv-store dst-w (sxg-node "shr" dst-boff (sxg-const 2)) rgba)
          (sxg-when-end dm))))
    (sxg-when-end m))
  (sxg-end)
  1)

(defun vicgrv-yuv-body ()
  "Build shared grv compute graph for multi-slot (0..7) scaled/cropped/blended VIC -> NV12/NV21 (BL + linear) -> 1.
   Processes 4 horizontal pixels per invocation so 32-bit Y and UV stores are completely race-free."
  (sxg-begin)
  (let* ((tx0-4 (sxg-param (sxg-const 0)))
         (ty0 (sxg-param (sxg-const 1)))
         (w4 (sxg-param (sxg-const 2)))
         (h (sxg-param (sxg-const 3)))
         (dst-y-w (sxg-param (sxg-const 4)))
         (dst-uv-w (sxg-param (sxg-const 5)))
         (dst-y-pitch (sxg-param (sxg-const 6)))
         (dst-uv-pitch (sxg-param (sxg-const 7)))
         (dst-bh (sxg-param (sxg-const 8)))
         (flags (sxg-param (sxg-const 9)))
         (lim (sxg-param (sxg-const 10)))
         (grid-w (sxg-param (sxg-const 11)))
         (n-slots (sxg-param (sxg-const 12)))
         (slots-w (sxg-param (sxg-const 13)))
         (dst-y-lim (sxg-param (sxg-const 14)))
         (dst-uv-lim (sxg-param (sxg-const 15)))
         (bg01 (sxg-param (sxg-const 16)))
         (bg23 (sxg-param (sxg-const 17)))
         (tx1 (sxg-param (sxg-const 18)))
         (tx0-exact (sxg-param (sxg-const 19)))
         (tidx (sxg-node "add" (sxg-gid 0) (sxg-node "mul" (sxg-gid 1) grid-w)))
         (total (sxg-node "mul" w4 h))
         (m (sxg-when-begin (sxg-node "ult" tidx total))))
    (declare (type u32 tx0-4 ty0 w4 h dst-y-w dst-uv-w dst-y-pitch dst-uv-pitch dst-bh flags lim grid-w
                   n-slots slots-w dst-y-lim dst-uv-lim bg01 bg23 tx1 tx0-exact tidx total m))
    (let* ((qx (sxg-node "urem" tidx w4))
           (py (sxg-node "udiv" tidx w4))
           (xbase (sxg-node "add" tx0-4 (sxg-node "shl" qx (sxg-const 2))))
           (dy (sxg-node "add" ty0 py))
           (bg0 (sxg-node "and" bg01 (sxg-const 1023)))
           (bg1 (sxg-node "and" (sxg-node "shr" bg01 (sxg-const 16)) (sxg-const 1023)))
           (bg2 (sxg-node "and" bg23 (sxg-const 1023)))
           (bg3 (sxg-node "and" (sxg-node "shr" bg23 (sxg-const 16)) (sxg-const 1023)))
           (swap-uv (sxg-node "ne" (sxg-node "and" flags (sxg-const 8)) (sxg-const 0)))
           (y-boff (vicgrv-gob-offset xbase dy dst-y-pitch dst-bh))
           (uv-boff (vicgrv-gob-offset xbase (sxg-node "shr" dy (sxg-const 1)) dst-uv-pitch dst-bh))
           (old-y (vicgrv-src-word (sxg-node "add" dst-y-w (sxg-node "shr" y-boff (sxg-const 2))) lim))
           (old-uv (vicgrv-src-word (sxg-node "add" dst-uv-w (sxg-node "shr" uv-boff (sxg-const 2))) lim)))
      (declare (type u32 qx py xbase dy bg0 bg1 bg2 bg3 swap-uv y-boff uv-boff old-y old-uv))
      (setf (aref *sxg-vals* 0) (sxg-const 0)
            (aref *sxg-vals* 1) (sxg-const 0)
            (aref *sxg-vals* 2) (sxg-const 0))
      (dotimes (j 3) (setf (aref *sxg-vtys* j) isel::+grv-u32+))
      (let* ((lp (sxg-loop-begin 3))
             (k (aref *sxg-vals* 0))
             (yword (aref *sxg-vals* 1))
             (uvword (aref *sxg-vals* 2))
             (dx (sxg-node "add" xbase k))
             (in-x (sxg-node "band" (sxg-node "bnot" (sxg-node "ult" dx tx0-exact)) (sxg-node "ult" dx tx1)))
             (sh8 (sxg-node "shl" k (sxg-const 3)))
             (tok (sxg-if-begin in-x)))
        (declare (type u32 lp k yword uvword dx in-x sh8 tok))
        ;; Inside [tx0-exact, tx1): evaluate slots
        (multiple-value-bind (p0 p1 p2 p3)
            (vicgrv-eval-slots dx dy n-slots slots-w bg0 bg1 bg2 bg3 lim)
          (declare (type u32 p0 p1 p2 p3) (ignore p3))
          (let* ((y8 (vicgrv-u10-to-u8 p0))
                 (u8 (vicgrv-u10-to-u8 p1))
                 (v8 (vicgrv-u10-to-u8 p2))
                 (c0 (sxg-node "select" swap-uv v8 u8))
                 (c1 (sxg-node "select" swap-uv u8 v8)))
            (declare (type u32 y8 u8 v8 c0 c1))
            (setf (aref *sxg-vals* 0) y8
                  (aref *sxg-vals* 1) c0
                  (aref *sxg-vals* 2) c1)
            (dotimes (j 3) (setf (aref *sxg-vtys* j) isel::+grv-u32+))))
        (sxg-if-else tok 3)
        ;; Outside [tx0-exact, tx1): preserve existing Y and UV bytes
        (let* ((uvsh (sxg-node "shl" (sxg-node "and" k (sxg-const 2)) (sxg-const 3)))
               (ey (sxg-node "and" (sxg-node "shr" old-y sh8) (sxg-const #xFF)))
               (ec0 (sxg-node "and" (sxg-node "shr" old-uv uvsh) (sxg-const #xFF)))
               (ec1 (sxg-node "and" (sxg-node "shr" old-uv (sxg-node "add" uvsh (sxg-const 8))) (sxg-const #xFF))))
          (declare (type u32 uvsh ey ec0 ec1))
          (setf (aref *sxg-vals* 0) ey
                (aref *sxg-vals* 1) ec0
                (aref *sxg-vals* 2) ec1)
          (dotimes (j 3) (setf (aref *sxg-vtys* j) isel::+grv-u32+)))
        (sxg-if-end tok 3)
        (let* ((ky (aref *sxg-vals* 0))
               (kc0 (aref *sxg-vals* 1))
               (kc1 (aref *sxg-vals* 2))
               (nyword (sxg-node "or" yword (sxg-node "shl" ky sh8)))
               (even-k (sxg-node "eq" (sxg-node "and" k (sxg-const 1)) (sxg-const 0)))
               (uv-pair (sxg-node "or" (sxg-node "shl" kc0 sh8)
                                  (sxg-node "shl" kc1 (sxg-node "add" sh8 (sxg-const 8)))))
               (nuvword (sxg-node "select" even-k (sxg-node "or" uvword uv-pair) uvword))
               (k1 (sxg-node "add" k (sxg-const 1))))
          (declare (type u32 ky kc0 kc1 nyword even-k uv-pair nuvword k1))
          (setf (aref *sxg-vals* 0) k1
                (aref *sxg-vals* 1) nyword
                (aref *sxg-vals* 2) nuvword)
          (dotimes (j 3) (setf (aref *sxg-vtys* j) isel::+grv-u32+))
          (sxg-loop-end lp 3 (sxg-node "ult" k1 (sxg-const 4)))))
      (let* ((final-y (aref *sxg-vals* 1))
             (final-uv (aref *sxg-vals* 2))
             (ym (sxg-when-begin (sxg-node "ult" (sxg-node "add" y-boff (sxg-const 3)) dst-y-lim))))
        (declare (type u32 final-y final-uv ym))
        (vicgrv-store dst-y-w (sxg-node "shr" y-boff (sxg-const 2)) final-y)
        (sxg-when-end ym)
        (let* ((even-y (sxg-node "eq" (sxg-node "and" dy (sxg-const 1)) (sxg-const 0)))
               (uv-ok (sxg-node "band" even-y
                                (sxg-node "band" (sxg-node "ne" dst-uv-lim (sxg-const 0))
                                          (sxg-node "ult" (sxg-node "add" uv-boff (sxg-const 3)) dst-uv-lim))))
               (uvm (sxg-when-begin uv-ok)))
          (declare (type u32 even-y uv-ok uvm))
          (vicgrv-store dst-uv-w (sxg-node "shr" uv-boff (sxg-const 2)) final-uv)
          (sxg-when-end uvm))))
    (sxg-when-end m))
  (sxg-end)
  1)

;;; ---- Host-neutral multi-slot staging table (shared by Vulkan detile.lisp & DX12 dx12grv.lisp) ----

(declaim (type u32 *vic-ms-count*)
         (type (simple-array u32 (8)) *vic-ms-dx0* *vic-ms-dy0* *vic-ms-dw* *vic-ms-dh*
               *vic-ms-sx0* *vic-ms-sy0* *vic-ms-sw* *vic-ms-sh*
               *vic-ms-y-lim* *vic-ms-uv-lim* *vic-ms-y-pitch* *vic-ms-uv-pitch*
               *vic-ms-src-bh* *vic-ms-vu* *vic-ms-mat-en* *vic-ms-msh*
               *vic-ms-blend* *vic-ms-alpha10* *vic-ms-clo* *vic-ms-chi*)
         (type (simple-array u64 (8)) *vic-ms-y-ea* *vic-ms-uv-ea*)
         (type (simple-array u32 (96)) *vic-ms-mat*))

(defparameter *vic-ms-count* 0)
(defparameter *vic-ms-dx0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-dy0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-dw* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-dh* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-sx0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-sy0* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-sw* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-sh* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-y-ea* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *vic-ms-y-lim* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-uv-ea* (make-array 8 :element-type 'u64 :initial-element 0))
(defparameter *vic-ms-uv-lim* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-y-pitch* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-uv-pitch* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-src-bh* (make-array 8 :element-type 'u32 :initial-element 255))
(defparameter *vic-ms-vu* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-mat-en* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-msh* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-blend* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-alpha10* (make-array 8 :element-type 'u32 :initial-element 1023))
(defparameter *vic-ms-clo* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vic-ms-chi* (make-array 8 :element-type 'u32 :initial-element 1023))
(defparameter *vic-ms-mat* (make-array 96 :element-type 'u32 :initial-element 0))

(defun present-vic-multi-reset ()
  "Reset staged multi-slot VIC descriptor count to 0."
  (setq *vic-ms-count* 0)
  nil)

(defun present-vic-multi-add-slot (dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim
                                   y-pitch uv-pitch src-bh vu mat-en msh blend alpha10 clo chi
                                   m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
  "Append one VIC slot (0..7) to the multi-slot staging table -> new slot count or 0 if full."
  (declare (type u64 y-ea uv-ea)
           (type u32 dx0 dy0 dw dh sx0 sy0 sw sh y-lim uv-lim y-pitch uv-pitch src-bh vu
                 mat-en msh blend alpha10 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23))
  (when (>= *vic-ms-count* 8)
    (return-from present-vic-multi-add-slot 0))
  (let* ((s *vic-ms-count*)
         (mb (* s 12)))
    (declare (type u32 s mb))
    (setf (aref *vic-ms-dx0* s) dx0 (aref *vic-ms-dy0* s) dy0
          (aref *vic-ms-dw* s) dw (aref *vic-ms-dh* s) dh
          (aref *vic-ms-sx0* s) sx0 (aref *vic-ms-sy0* s) sy0
          (aref *vic-ms-sw* s) sw (aref *vic-ms-sh* s) sh
          (aref *vic-ms-y-ea* s) y-ea (aref *vic-ms-y-lim* s) y-lim
          (aref *vic-ms-uv-ea* s) uv-ea (aref *vic-ms-uv-lim* s) uv-lim
          (aref *vic-ms-y-pitch* s) y-pitch (aref *vic-ms-uv-pitch* s) uv-pitch
          (aref *vic-ms-src-bh* s) src-bh (aref *vic-ms-vu* s) vu
          (aref *vic-ms-mat-en* s) mat-en (aref *vic-ms-msh* s) msh
          (aref *vic-ms-blend* s) blend (aref *vic-ms-alpha10* s) alpha10
          (aref *vic-ms-clo* s) clo (aref *vic-ms-chi* s) chi
          (aref *vic-ms-mat* mb) m00 (aref *vic-ms-mat* (+ mb 1)) m01
          (aref *vic-ms-mat* (+ mb 2)) m02 (aref *vic-ms-mat* (+ mb 3)) m03
          (aref *vic-ms-mat* (+ mb 4)) m10 (aref *vic-ms-mat* (+ mb 5)) m11
          (aref *vic-ms-mat* (+ mb 6)) m12 (aref *vic-ms-mat* (+ mb 7)) m13
          (aref *vic-ms-mat* (+ mb 8)) m20 (aref *vic-ms-mat* (+ mb 9)) m21
          (aref *vic-ms-mat* (+ mb 10)) m22 (aref *vic-ms-mat* (+ mb 11)) m23)
    (setq *vic-ms-count* (+ s 1))
    *vic-ms-count*))

(defun present-vic-multi-has-bl-src-p ()
  "Return 1 if any staged multi-slot VIC source uses Tegra block-linear (src-bh /= 255), else 0."
  (dotimes (i *vic-ms-count*)
    (when (/= (aref *vic-ms-src-bh* i) 255)
      (return-from present-vic-multi-has-bl-src-p 1)))
  0)

;;; ---- Host-neutral WMEM write-watch tracking for GPU-staged NVDEC NV12 slots (0..3) ----

(declaim (type (simple-array u64 (4)) *vic-nvdec-wseen*))
(defparameter *vic-nvdec-wseen* (make-array 4 :element-type 'u64 :initial-element 0))

(defun vicgrv-nvdec-watch-reset ()
  "Clear recorded WMEM watch clocks for all 4 GPU-staged NVDEC slots."
  (dotimes (i 4) (setf (aref *vic-nvdec-wseen* i) 0))
  nil)

(defun vicgrv-nvdec-watch-arm (luma-ea luma-lim chroma-ea chroma-lim)
  "Arm WMEM write-watch on [LUMA-EA, +LUMA-LIM) and [CHROMA-EA, +CHROMA-LIM) -> watch clock (>0) or 0 if unavailable."
  (declare (type u64 luma-ea chroma-ea) (type u32 luma-lim chroma-lim))
  (when (= (core:host-wmem-watch-supported) 0)
    (return-from vicgrv-nvdec-watch-arm 0))
  (let ((y-pa (ldb (byte 39 0) luma-ea))
        (c-pa (ldb (byte 39 0) chroma-ea)))
    (declare (type u64 y-pa c-pa))
    (when (or (< (core:host-wmem-watch-arm y-pa luma-lim) 0)
              (< (core:host-wmem-watch-arm c-pa chroma-lim) 0))
      (return-from vicgrv-nvdec-watch-arm 0))
    (core:host-wmem-watch-clock)))

(defun vicgrv-nvdec-watch-record (slot1 wseen)
  "Record WMEM watch clock WSEEN for 1-based NVDEC slot SLOT1."
  (declare (type u32 slot1) (type u64 wseen))
  (when (and (>= slot1 1) (<= slot1 4))
    (setf (aref *vic-nvdec-wseen* (- slot1 1)) wseen))
  nil)

(defun vicgrv-nvdec-watch-clean-p (slot1 luma-ea luma-lim chroma-ea chroma-lim)
  "Return 1 if neither Y nor UV guest WMEM span has been written since SLOT1 was published, else 0."
  (declare (type u32 slot1 luma-lim chroma-lim) (type u64 luma-ea chroma-ea))
  (when (or (= (core:host-wmem-watch-supported) 0) (< slot1 1) (> slot1 4))
    (return-from vicgrv-nvdec-watch-clean-p 0))
  (let ((wseen (aref *vic-nvdec-wseen* (- slot1 1))))
    (declare (type u64 wseen))
    (when (= wseen 0)
      (return-from vicgrv-nvdec-watch-clean-p 0))
    (when (= (core:host-wmem-watch-clock) wseen)
      (return-from vicgrv-nvdec-watch-clean-p 1))
    (let ((y-pa (ldb (byte 39 0) luma-ea))
          (c-pa (ldb (byte 39 0) chroma-ea)))
      (declare (type u64 y-pa c-pa))
      (if (or (/= (core:host-wmem-watch-written-since-p y-pa luma-lim wseen) 0)
              (/= (core:host-wmem-watch-written-since-p c-pa chroma-lim wseen) 0))
          (progn
            (setf (aref *vic-nvdec-wseen* (- slot1 1)) 0)
            0)
          1))))
