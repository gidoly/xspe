;;;; depthpack.lisp - shared core:grv compute shader for packed depth/stencil readback.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Packs separate depth (u32 word per pixel: IEEE f32 or 24-bit unorm in low bits)
;;;; and stencil (u8 byte per pixel, four bytes per u32 word) buffers into guest
;;;; packed depth/stencil layout in one 64-lane 1D compute dispatch:
;;;;   mode 0 (+depthpack-z32f-s8+): 8 B/px  [depth_f32, stencil_u8]
;;;;   mode 1 (+depthpack-s8-z24+):  4 B/px  (z24 << 8) | stencil_u8
;;;;   mode 2 (+depthpack-z24-s8+):  4 B/px  z24 | (stencil_u8 << 24)
;;;;   mode 3 (+depthpack-z24-x8+):  4 B/px  z24
;;;;
;;;; Parameter block at dynamic offset (param 0) on flat SSBO binding 1:
;;;;   word 0: npixels       total pixels (w * h)
;;;;   word 1: depth-word    first u32 word offset of depth[] relative to block base
;;;;   word 2: out-word      first u32 word offset of output words[] relative to block base
;;;;   word 3: stencil-word  first u32 word offset of stencil[] relative to block base
;;;;   word 4: mode          0..3 (+depthpack-*)
;;;;   word 5: depth-float   1 when depth[] holds IEEE f32 (clamp [0,1] * 16777215.0, roundEven)
;;;;   word 6: inv-row       invocations per Y row (64 * gx)
;;;;
;;;; Expressed once in core:grv (sxgrv.lisp) so Vulkan (grvspv), DX12 (grvdxil),
;;;; and Metal (grvair, UNVERIFIED) compile from the same IR graph.

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+depthpack-z32f-s8+ +depthpack-s8-z24+ +depthpack-z24-s8+ +depthpack-z24-x8+
            depthpack-mode-of-zcode depthpack-bpp depthpack-body depthpack-ref-pack)))

(defconstant +depthpack-z32f-s8+ 0 "8 B/px: [f32 depth, u8 stencil]")
(defconstant +depthpack-s8-z24+  1 "4 B/px: (z24 << 8) | s8")
(defconstant +depthpack-z24-s8+  2 "4 B/px: z24 | (s8 << 24)")
(defconstant +depthpack-z24-x8+  3 "4 B/px: z24 (low 24 bits)")

(defun depthpack-mode-of-zcode (zcode)
  "Map guest Maxwell depth/stencil format ZCODE to a +DEPTHPACK-* mode, or #xFFFFFFFF if not packed."
  (declare (type u32 zcode))
  (case zcode
    (#x19 +depthpack-z32f-s8+)
    (#x14 +depthpack-s8-z24+)
    (#x16 +depthpack-z24-s8+)
    (#x15 +depthpack-z24-x8+)
    (otherwise #xFFFFFFFF)))

(defun depthpack-bpp (mode)
  "Packed guest bytes per pixel for depthpack MODE (8 for Z32F_S8, 4 for 24-bit modes)."
  (declare (type u32 mode))
  (if (= mode +depthpack-z32f-s8+) 8 4))

(defun depthpack-load-stencil (base s-off i)
  "Load and unpack the 8-bit stencil byte for pixel I from the packed stencil buffer at S-OFF."
  (declare (type u32 base s-off i))
  (let* ((s-idx (sxg-node "add" s-off (sxg-node "shr" i (sxg-const 2))))
         (s-w   (sxg-load 1 (sxg-node "add" base (sxg-node "shl" s-idx (sxg-const 2)))))
         (s-sh  (sxg-node "shl" (sxg-node "and" i (sxg-const 3)) (sxg-const 3))))
    (declare (type u32 s-idx s-w s-sh))
    (sxg-node "and" (sxg-node "shr" s-w s-sh) (sxg-const #xFF))))

(defun depthpack-body ()
  "Build the 64-lane 1D core:grv depth/stencil pack compute graph (sxg-begin .. sxg-end) -> 1."
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
  (sxg-begin)
  (let* ((npix   (sxg-param (sxg-const 0)))
         (d-off  (sxg-param (sxg-const 1)))
         (o-off  (sxg-param (sxg-const 2)))
         (s-off  (sxg-param (sxg-const 3)))
         (mode   (sxg-param (sxg-const 4)))
         (dflt   (sxg-param (sxg-const 5)))
         (invrow (sxg-param (sxg-const 6)))
         (base   (sxg-node "param" :imm 0))
         (i      (sxg-node "add" (sxg-gid 0) (sxg-node "mul" (sxg-gid 1) invrow)))
         (m-out  (sxg-when-begin (sxg-node "ult" i npix))))
    (declare (type u32 npix d-off o-off s-off mode dflt invrow base i m-out))
    (let* ((d-w    (sxg-load 1 (sxg-node "add" base (sxg-node "shl" (sxg-node "add" d-off i) (sxg-const 2)))))
           (is-z32 (sxg-node "eq" mode (sxg-const +depthpack-z32f-s8+))))
      (declare (type u32 d-w is-z32))
      ;; Mode 0: Z32F_S8 (8 B/px: f32 depth word, then zero-extended stencil byte word)
      (let ((m0 (sxg-when-begin is-z32)))
        (declare (type u32 m0))
        (let* ((s  (depthpack-load-stencil base s-off i))
               (w0 (sxg-node "add" o-off (sxg-node "shl" i (sxg-const 1))))
               (w1 (sxg-node "add" w0 (sxg-const 1))))
          (declare (type u32 s w0 w1))
          (sxg-store 1 (sxg-node "add" base (sxg-node "shl" w0 (sxg-const 2))) d-w)
          (sxg-store 1 (sxg-node "add" base (sxg-node "shl" w1 (sxg-const 2))) s))
        (sxg-when-end m0))
      ;; Modes 1..3: 24-bit depth + 8-bit stencil/pad (4 B/px)
      (let ((m1 (sxg-when-begin (sxg-node "ne" mode (sxg-const +depthpack-z32f-s8+)))))
        (declare (type u32 m1))
        (let* ((c0      (sxg-const #x00000000)) ; 0.0f
               (c1      (sxg-const #x3F800000)) ; 1.0f
               (c24     (sxg-const #x4B7FFFFF)) ; 16777215.0f
               ;; NaN-safe clamp: fmax2(0.0, d) keeps 0.0 on NaN, then fmin2(..., 1.0)
               (clamped (sxg-node "fmin2" (sxg-node "fmax2" c0 d-w) c1))
               (scaled  (sxg-node "fmul" clamped c24))
               (z-flt   (sxg-node "and" (sxg-node "f2u" (sxg-node "fround" scaled)) (sxg-const #xFFFFFF)))
               (z-int   (sxg-node "and" d-w (sxg-const #xFFFFFF)))
               (z       (sxg-node "select" (sxg-node "ne" dflt (sxg-const 0)) z-flt z-int))
               (ow-addr (sxg-node "add" base (sxg-node "shl" (sxg-node "add" o-off i) (sxg-const 2)))))
          (declare (type u32 c0 c1 c24 clamped scaled z-flt z-int z ow-addr))
          ;; Mode 3: Z24_X8 skips stencil load completely
          (let ((m2 (sxg-when-begin (sxg-node "eq" mode (sxg-const +depthpack-z24-x8+)))))
            (declare (type u32 m2))
            (sxg-store 1 ow-addr z)
            (sxg-when-end m2))
          ;; Modes 1..2: S8_Z24 / Z24_S8 load stencil guarded by (ne mode +depthpack-z24-x8+)
          (let ((m3 (sxg-when-begin (sxg-node "ne" mode (sxg-const +depthpack-z24-x8+)))))
            (declare (type u32 m3))
            (let* ((s       (depthpack-load-stencil base s-off i))
                   (p-s8z24 (sxg-node "or" (sxg-node "shl" z (sxg-const 8)) s))
                   (p-z24s8 (sxg-node "or" z (sxg-node "shl" s (sxg-const 24))))
                   (packed  (sxg-node "select" (sxg-node "eq" mode (sxg-const +depthpack-s8-z24+)) p-s8z24 p-z24s8)))
              (declare (type u32 s p-s8z24 p-z24s8 packed))
              (sxg-store 1 ow-addr packed))
            (sxg-when-end m3)))
        (sxg-when-end m1)))
    (sxg-when-end m-out))
  (sxg-end)
  1)

(defun depthpack-ref-pack (d-w s mode depth-float)
  "CPU reference packer for one pixel -> (values word0 word1) matching DEPTHPACK-BODY."
  (declare (type u32 d-w s mode depth-float))
  (let ((sb (logand s #xFF)))
    (declare (type u32 sb))
    (if (= mode +depthpack-z32f-s8+)
        (values d-w sb)
        (let ((z (if (/= depth-float 0)
                     (let* ((f (core:bits-f32 d-w))
                            (cl (if (/= f f) 0.0 (min 1.0 (max 0.0 f)))))
                       (ldb (byte 24 0) (core:fcvt-to-int :f32 :rne (core:f32-bits (* cl 16777215.0)) 0 #xFFFFFF)))
                     (logand d-w #xFFFFFF))))
          (declare (type u32 z))
          (values (cond ((= mode +depthpack-s8-z24+) (logior (ash z 8) sb))
                        ((= mode +depthpack-z24-s8+) (logior z (ash sb 24)))
                        (t z))
                  0)))))
