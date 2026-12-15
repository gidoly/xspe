;;;; texdec.lisp - GPU compute decode shaders for compressed textures, lowered from core/codec/{bc,astc,etc}.lisp via SX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each codec shader decodes linear rows of blocks from the upload buffer
;;;; into unpacked texels in the same upload buffer (set 1 binding 2, 64
;;;; invocations per workgroup, same layout as detile.lisp), ready for
;;;; host-vkp-texture-copy.
;;;;
;;;; Single description: all decode mathematics and tables are authored once
;;;; in src/core/codec/bc.lisp, src/core/codec/astc.lisp, and src/core/codec/etc.lisp (via DEFCODEC-*), and
;;;; compiled here through SX (DEFINE-SX-CODECS) to 32-bit SPIR-V 1.0
;;;; compute modules (no ShaderInt64 or Int8 required).
;;;;
;;;; Parameter block at dynamic offset AT (words):
;;;;   0  texel count (width * height)
;;;;   1  source blocks' first word (16)
;;;;   2  output texels' first word
;;;;   3  width in texels
;;;;   4  blocks per row (ceil(width / bw))
;;;;   5  last valid source word index
;;;;   6  invocations per dispatch row (64 * gx)
;;;;   7  mode flags (bit 0: ASTC sRGB; bit 1: float output for BC4/BC5)
;;;;   8  block width (bw: 1, 4..12)
;;;;   9  block height (bh: 1, 4..12)

(in-package :present)

(declaim (type (simple-array (unsigned-byte 64) (20)) *texdec-pipes*))
(defparameter *texdec-pipes* (make-array 20 :element-type '(unsigned-byte 64) :initial-element 0))

;;; Compile all *CODEC-CONSTS*, *CODEC-TABLES*, and *CODEC-FNS* into static SX SPIR-V emitters.
(define-sx-codecs)

(defmacro texdec-format-kind (code)
  "the +TEXDEC-*+ decoder kind for guest texture format CODE (derived from *TEXFMTS*), or 0"
  `(case ,code
     ,@(loop for f in *texfmts*
             for codec = (and (not (tf-host f)) (member :texture (tf-usage f)) (tf-codec f))
             for kind = (and codec (texdec-kind-of-codec codec))
             when (and kind (/= kind 0)) collect `(,(tf-code f) ,kind))
     (otherwise 0)))

(defmacro texdec-format-block-w (code)
  "block width in texels for codec guest format CODE (derived from *TEXFMTS*), or 1"
  `(case ,code
     ,@(loop for f in *texfmts*
             when (and (not (tf-host f)) (member :texture (tf-usage f)) (tf-codec f))
             collect `(,(tf-code f) ,(first (tf-block f))))
     (otherwise 1)))

(defmacro texdec-format-block-h (code)
  "block height in texels for codec guest format CODE (derived from *TEXFMTS*), or 1"
  `(case ,code
     ,@(loop for f in *texfmts*
             when (and (not (tf-host f)) (member :texture (tf-usage f)) (tf-codec f))
             collect `(,(tf-code f) ,(second (tf-block f))))
     (otherwise 1)))

(defun texdec-src-word (word-off)
  "read source block word WORD-OFF relative to (param 1), clamped to (param 5), as u32"
  (declare (type u32 word-off))
  (let* ((base (sx-cast 5 (sx-param (sx-const 1))))
         (lim (sx-cast 5 (sx-param (sx-const 5))))
         (idx (sx-glsl-i2 (isa.spirv::glsl-inst UMin) 5
                          (isa.spirv:spv-op *present-spv* OpIAdd *sx-u32* :new base (sx-cast 5 word-off))
                          lim)))
    (declare (type u32 base lim idx))
    (sx-cast 5 (sx-param (sx-cast 0 idx)))))

(defun texdec-store (word-off val)
  "store u32 value VAL into upload buffer at (param 2) + WORD-OFF"
  (declare (type u32 word-off val))
  (let* ((m *present-spv*)
         (dst (sx-cast 5 (sx-param (sx-const 2))))
         (idx (sx-note (isa.spirv:spv-op m OpIAdd *sx-u32* :new dst (sx-cast 5 word-off)) 5))
         (ival (isa.spirv:spv-op m OpBitcast *sx-i32* :new val)))
    (declare (type u32 dst idx ival))
    (detile-store (sx-cast 0 idx) ival)))

(defun texdec-block-word-base (tidx bwords)
  "emit (bidx * BWORDS, lx, ly) for texel index TIDX into *TEXDEC-BXY* -> bword-base u32"
  (declare (type u32 tidx bwords))
  nil)

(defun texdec-r16-kind-p (kind)
  (or (= kind +texdec-bc4-unorm+) (= kind +texdec-bc4-snorm+)
      (= kind +texdec-eac-unorm+) (= kind +texdec-eac-snorm+)))

(defun texdec-snorm-kind-p (kind)
  (or (= kind +texdec-bc4-snorm+) (= kind +texdec-bc5-snorm+)
      (= kind +texdec-eac-snorm+) (= kind +texdec-eacx2-snorm+)))

(defun texdec-8byte-block-p (kind)
  (or (= kind +texdec-bc1+) (= kind +texdec-etc2-rgb+) (= kind +texdec-etc2-rgb-a1+)))

(defun texdec-call-r16 (kind lo hi lx ly)
  "decode a single 16-bit R16 UNORM/SNORM texel for KIND (BC4 or EAC_R)"
  (declare (type u32 kind lo hi lx ly))
  (cond ((= kind +texdec-bc4-snorm+) (sx-codec-call core::bc4-snorm-texel lo hi lx ly))
        ((= kind +texdec-eac-unorm+) (sx-codec-call core::eac-r11-unorm-texel lo hi lx ly))
        ((= kind +texdec-eac-snorm+) (sx-codec-call core::eac-r11-snorm-texel lo hi lx ly))
        (t (sx-codec-call core::bc4-unorm-texel lo hi lx ly))))

(defun texdec-emit-r16 (kind snorm tidx v1-var)
  "emit R16 UNORM/SNORM body for invocation index TIDX (packed u16 pairs using V1-VAR or f32 output via flag bit 1)"
  (declare (type u32 kind snorm tidx v1-var))
  (let* ((m *present-spv*)
         (texels (sx-cast 5 (sx-param (sx-const 0))))
         (w (sx-cast 5 (sx-param (sx-const 3))))
         (bx-row (sx-cast 5 (sx-param (sx-const 4))))
         (flags (sx-cast 5 (sx-param (sx-const 7))))
         (c0 (sx-uconst 0)) (c1 (sx-uconst 1)) (c2 (sx-uconst 2)) (c4 (sx-uconst 4))
         (flt (isa.spirv:spv-op m OpINotEqual *sx-bool* :new
                                (isa.spirv:spv-op m OpBitwiseAnd *sx-u32* :new flags c2) c0)))
    (declare (type u32 texels w bx-row flags c0 c1 c2 c4 flt))
    (sx-ctl-if flt)
    ;; Float output (R32_SFLOAT, 1 word per texel)
    (let ((in-bounds (isa.spirv:spv-op m OpULessThan *sx-bool* :new tidx texels)))
      (declare (type u32 in-bounds))
      (sx-ctl-if in-bounds)
      (let* ((py (sx-udiv tidx w)) (px (sx-umod tidx w))
             (bx (sx-udiv px c4)) (by (sx-udiv py c4))
             (lx (sx-umod px c4)) (ly (sx-umod py c4))
             (bidx (isa.spirv:spv-op m OpIAdd *sx-u32* :new bx
                                     (isa.spirv:spv-op m OpIMul *sx-u32* :new by bx-row)))
             (wbase (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new bidx c1))
             (lo (texdec-src-word wbase))
             (hi (texdec-src-word (isa.spirv:spv-op m OpIAdd *sx-u32* :new wbase c1)))
             (v (texdec-call-r16 kind lo hi lx ly)))
        (declare (type u32 py px bx by lx ly bidx wbase lo hi v))
        (texdec-store tidx (if (= snorm 1) (sx-snorm-to-f32 v) (sx-unorm-to-f32 v))))
      (sx-ctl-else)
      (sx-ctl-end))
    (sx-ctl-else)
    ;; Packed R16 output (2 texels per 32-bit word: t0 = 2 * tidx, t1 = t0 + 1)
    (let* ((t0 (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new tidx c1))
           (has0 (isa.spirv:spv-op m OpULessThan *sx-bool* :new t0 texels)))
      (declare (type u32 t0 has0))
      (sx-ctl-if has0)
      (let* ((py0 (sx-udiv t0 w)) (px0 (sx-umod t0 w))
             (bx0 (sx-udiv px0 c4)) (by0 (sx-udiv py0 c4))
             (lx0 (sx-umod px0 c4)) (ly0 (sx-umod py0 c4))
             (bidx0 (isa.spirv:spv-op m OpIAdd *sx-u32* :new bx0
                                      (isa.spirv:spv-op m OpIMul *sx-u32* :new by0 bx-row)))
             (wb0 (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new bidx0 c1))
             (lo0 (texdec-src-word wb0))
             (hi0 (texdec-src-word (isa.spirv:spv-op m OpIAdd *sx-u32* :new wb0 c1)))
             (v0 (texdec-call-r16 kind lo0 hi0 lx0 ly0))
             (t1 (isa.spirv:spv-op m OpIAdd *sx-u32* :new t0 c1))
             (has1 (isa.spirv:spv-op m OpULessThan *sx-bool* :new t1 texels))
             (slot1 (sx-uconst 0)))
        (declare (type u32 py0 px0 bx0 by0 lx0 ly0 bidx0 wb0 lo0 hi0 v0 t1 has1 slot1))
        (sx-store v1-var 5 slot1)
        (sx-ctl-if has1)
        (let* ((py1 (sx-udiv t1 w)) (px1 (sx-umod t1 w))
               (bx1 (sx-udiv px1 c4)) (by1 (sx-udiv py1 c4))
               (lx1 (sx-umod px1 c4)) (ly1 (sx-umod py1 c4))
               (bidx1 (isa.spirv:spv-op m OpIAdd *sx-u32* :new bx1
                                        (isa.spirv:spv-op m OpIMul *sx-u32* :new by1 bx-row)))
               (wb1 (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new bidx1 c1))
               (lo1 (texdec-src-word wb1))
               (hi1 (texdec-src-word (isa.spirv:spv-op m OpIAdd *sx-u32* :new wb1 c1)))
               (v1 (texdec-call-r16 kind lo1 hi1 lx1 ly1)))
          (declare (type u32 py1 px1 bx1 by1 lx1 ly1 bidx1 wb1 lo1 hi1 v1))
          (sx-store v1-var 5 v1))
        (sx-ctl-else)
        (sx-ctl-end)
        (let* ((hi-val (sx-load 5 v1-var))
               (packed (isa.spirv:spv-op m OpBitwiseOr *sx-u32* :new v0
                                         (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new hi-val (sx-uconst 16)))))
          (declare (type u32 hi-val packed))
          (texdec-store tidx packed)))
      (sx-ctl-else)
      (sx-ctl-end))
    (sx-ctl-end))
  nil)

(defun texdec-emit-body (kind)
  "emit the complete compute module body for codec KIND (called after DETILE-BEGIN-HEAD)"
  (declare (type u32 kind))
  (let ((main (detile-begin-head)))
    (declare (type u32 main))
    ;; Prepare all callee OpFunctions and Private tables BEFORE main opens
    (case kind
      (1 (sx-codec-prepare core::bc1-texel))
      (2 (sx-codec-prepare core::bc2-texel-words))
      (3 (sx-codec-prepare core::bc3-texel-words))
      (4 (sx-codec-prepare core::bc4-unorm-texel))
      (5 (sx-codec-prepare core::bc4-snorm-texel))
      (6 (sx-codec-prepare core::bc5-unorm-texel))
      (7 (sx-codec-prepare core::bc5-snorm-texel))
      ((8 9) (sx-codec-prepare core::bc6h-texel-words))
      (10 (sx-codec-prepare core::bc7-texel))
      (11 (sx-codec-prepare core::e5b9g9r9-texel-words))
      (12 (sx-codec-prepare core::astc-texel))
      (13 (sx-codec-prepare core::etc2-rgb-texel))
      (14 (sx-codec-prepare core::etc2-rgb-a1-texel))
      (15 (sx-codec-prepare core::etc2-rgba-texel))
      (16 (sx-codec-prepare core::eac-r11-unorm-texel))
      (17 (sx-codec-prepare core::eac-r11-snorm-texel))
      (18 (sx-codec-prepare core::eac-rg11-unorm-texel))
      (19 (sx-codec-prepare core::eac-rg11-snorm-texel)))
    (detile-begin-main main)
    (let* ((m *present-spv*)
           (v1-var (if (texdec-r16-kind-p kind) (sx-alloca 5) 0))
           (tidx (sx-cast 5 (sx (+ (sx-gid 0) (* (sx-gid 1) (param 6)))))))
      (declare (type u32 v1-var tidx))
      (when (texdec-r16-kind-p kind)
        (texdec-emit-r16 kind (if (texdec-snorm-kind-p kind) 1 0) tidx v1-var)
        (return-from texdec-emit-body nil))
      (let* ((texels (sx-cast 5 (sx-param (sx-const 0))))
             (merge (sx-when-begin (isa.spirv:spv-op m OpULessThan *sx-bool* :new tidx texels))))
        (declare (type u32 texels merge))
        (if (= kind +texdec-e5b9g9r9+)
            (let* ((w0 (texdec-src-word tidx))
                   (px (sx-codec-table core::*bc6-px*)))
              (declare (type u32 w0 px))
              (sx-codec-call core::e5b9g9r9-texel-words w0)
              (let* ((r (sx-aref px 5 (sx-uconst 0)))
                     (g (sx-aref px 5 (sx-uconst 1)))
                     (b (sx-aref px 5 (sx-uconst 2)))
                     (a (sx-aref px 5 (sx-uconst 3)))
                     (lo (isa.spirv:spv-op m OpBitwiseOr *sx-u32* :new r
                                           (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new g (sx-uconst 16))))
                     (hi (isa.spirv:spv-op m OpBitwiseOr *sx-u32* :new b
                                           (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new a (sx-uconst 16))))
                     (out-idx (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new tidx (sx-uconst 1))))
                (declare (type u32 r g b a lo hi out-idx))
                (texdec-store out-idx lo)
                (texdec-store (isa.spirv:spv-op m OpIAdd *sx-u32* :new out-idx (sx-uconst 1)) hi)))
            (let* ((w (sx-cast 5 (sx-param (sx-const 3))))
                   (bx-row (sx-cast 5 (sx-param (sx-const 4))))
                   (bw (if (= kind +texdec-astc+) (sx-cast 5 (sx-param (sx-const 8))) (sx-uconst 4)))
                   (bh (if (= kind +texdec-astc+) (sx-cast 5 (sx-param (sx-const 9))) (sx-uconst 4)))
                   (py (sx-udiv tidx w)) (px (sx-umod tidx w))
                   (bx (sx-udiv px bw)) (by (sx-udiv py bh))
                   (lx (sx-umod px bw)) (ly (sx-umod py bh))
                   (bidx (isa.spirv:spv-op m OpIAdd *sx-u32* :new bx
                                           (isa.spirv:spv-op m OpIMul *sx-u32* :new by bx-row)))
                   (wsh (if (texdec-8byte-block-p kind) (sx-uconst 1) (sx-uconst 2)))
                   (wbase (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new bidx wsh))
                   (w0 (texdec-src-word wbase))
                   (w1 (texdec-src-word (isa.spirv:spv-op m OpIAdd *sx-u32* :new wbase (sx-uconst 1)))))
              (declare (type u32 w bx-row bw bh py px bx by lx ly bidx wsh wbase w0 w1))
              (cond
                ((texdec-8byte-block-p kind)
                 (texdec-store tidx
                               (cond ((= kind +texdec-etc2-rgb+) (sx-codec-call core::etc2-rgb-texel w0 w1 lx ly))
                                     ((= kind +texdec-etc2-rgb-a1+) (sx-codec-call core::etc2-rgb-a1-texel w0 w1 lx ly))
                                     (t (sx-codec-call core::bc1-texel w0 w1 lx ly)))))
                (t
                 (let ((w2 (texdec-src-word (isa.spirv:spv-op m OpIAdd *sx-u32* :new wbase (sx-uconst 2))))
                       (w3 (texdec-src-word (isa.spirv:spv-op m OpIAdd *sx-u32* :new wbase (sx-uconst 3)))))
                   (declare (type u32 w2 w3))
                   (cond
                     ((= kind +texdec-bc2+)
                      (texdec-store tidx (sx-codec-call core::bc2-texel-words w0 w1 w2 w3 lx ly)))
                     ((= kind +texdec-bc3+)
                      (texdec-store tidx (sx-codec-call core::bc3-texel-words w0 w1 w2 w3 lx ly)))
                     ((= kind +texdec-etc2-rgba+)
                      (texdec-store tidx (sx-codec-call core::etc2-rgba-texel w0 w1 w2 w3 lx ly)))
                     ((or (= kind +texdec-bc5-unorm+) (= kind +texdec-bc5-snorm+)
                          (= kind +texdec-eacx2-unorm+) (= kind +texdec-eacx2-snorm+))
                      (let* ((sn (if (texdec-snorm-kind-p kind) 1 0))
                             (rg (cond ((= kind +texdec-bc5-snorm+) (sx-codec-call core::bc5-snorm-texel w0 w1 w2 w3 lx ly))
                                       ((= kind +texdec-eacx2-unorm+) (sx-codec-call core::eac-rg11-unorm-texel w0 w1 w2 w3 lx ly))
                                       ((= kind +texdec-eacx2-snorm+) (sx-codec-call core::eac-rg11-snorm-texel w0 w1 w2 w3 lx ly))
                                       (t (sx-codec-call core::bc5-unorm-texel w0 w1 w2 w3 lx ly))))
                             (flags (sx-cast 5 (sx-param (sx-const 7))))
                             (flt (isa.spirv:spv-op m OpINotEqual *sx-bool* :new
                                                    (isa.spirv:spv-op m OpBitwiseAnd *sx-u32* :new flags (sx-uconst 2))
                                                    (sx-uconst 0))))
                        (declare (type u32 sn rg flags flt))
                        (sx-ctl-if flt)
                        (let* ((r16 (isa.spirv:spv-op m OpBitwiseAnd *sx-u32* :new rg (sx-uconst #xFFFF)))
                               (g16 (isa.spirv:spv-op m OpShiftRightLogical *sx-u32* :new rg (sx-uconst 16)))
                               (rf (if (= sn 1) (sx-snorm-to-f32 r16) (sx-unorm-to-f32 r16)))
                               (gf (if (= sn 1) (sx-snorm-to-f32 g16) (sx-unorm-to-f32 g16)))
                               (out-idx (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new tidx (sx-uconst 1))))
                          (declare (type u32 r16 g16 rf gf out-idx))
                          (texdec-store out-idx rf)
                          (texdec-store (isa.spirv:spv-op m OpIAdd *sx-u32* :new out-idx (sx-uconst 1)) gf))
                        (sx-ctl-else)
                        (texdec-store tidx rg)
                        (sx-ctl-end)))
                     ((or (= kind +texdec-bc6h-uf16+) (= kind +texdec-bc6h-sf16+))
                      (let ((px-arr (sx-codec-table core::*bc6-px*))
                            (sf (sx-uconst (if (= kind +texdec-bc6h-sf16+) 1 0))))
                        (declare (type u32 px-arr sf))
                        (sx-codec-call core::bc6h-texel-words w0 w1 w2 w3 lx ly sf)
                        (let* ((r (sx-aref px-arr 5 (sx-uconst 0)))
                               (g (sx-aref px-arr 5 (sx-uconst 1)))
                               (b (sx-aref px-arr 5 (sx-uconst 2)))
                               (a (sx-aref px-arr 5 (sx-uconst 3)))
                               (lo (isa.spirv:spv-op m OpBitwiseOr *sx-u32* :new r
                                                     (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new g (sx-uconst 16))))
                               (hi (isa.spirv:spv-op m OpBitwiseOr *sx-u32* :new b
                                                     (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new a (sx-uconst 16))))
                               (out-idx (isa.spirv:spv-op m OpShiftLeftLogical *sx-u32* :new tidx (sx-uconst 1))))
                          (declare (type u32 r g b a lo hi out-idx))
                          (texdec-store out-idx lo)
                          (texdec-store (isa.spirv:spv-op m OpIAdd *sx-u32* :new out-idx (sx-uconst 1)) hi))))
                     ((= kind +texdec-bc7+)
                      (texdec-store tidx (sx-codec-call core::bc7-texel w0 w1 w2 w3 lx ly)))
                     ((= kind +texdec-astc+)
                      (let* ((flags (sx-cast 5 (sx-param (sx-const 7))))
                             (srgb (isa.spirv:spv-op m OpBitwiseAnd *sx-u32* :new flags (sx-uconst 1))))
                        (declare (type u32 flags srgb))
                        (texdec-store tidx (sx-codec-call core::astc-texel w0 w1 w2 w3 bw bh lx ly srgb))))))))))
        (sx-when-end merge)))
  nil))

(defun texdec-build-module (kind)
  "build the SPIR-V compute module for codec KIND into *PRESENT-SPV* -> word count in *PRESENT-SPV-WORDS*"
  (declare (type u32 kind))
  (texdec-emit-body kind)
  (sx-end)
  (isa.spirv:spv-finish *present-spv* *present-spv-words* #x00010000))

(defun texdec-dispatch-block (p kind at width height bw bh flags)
  "run GPU compute decoder KIND over block AT for WIDTH x HEIGHT texels with BW x BH block and FLAGS -> dst offset or #xFFFFFFFF"
  (declare (type present p) (type u32 kind at width height bw bh flags))
  (when (or (< kind 1) (>= kind +texdec-count+)) (return-from texdec-dispatch-block #xFFFFFFFF))
  (when (= (aref *texdec-pipes* kind) 0)
    (texdec-emit-body kind)
    (setf (aref *texdec-pipes* kind) (detile-pipeline-of p)))
  (let ((pipe (aref *texdec-pipes* kind)))
    (declare (type u64 pipe))
    (if (= pipe 0)
        #xFFFFFFFF
        (let* ((texels (* width height))
               (blocks-x (floor (+ width (- bw 1)) bw))
               (invocs (if (and (texdec-r16-kind-p kind) (= (logand flags 2) 0))
                           (floor (+ texels 1) 2)
                           texels))
               (groups (floor (+ (max 1 invocs) 63) 64))
               (gx (min groups 32768))
               (gy (floor (+ groups gx -1) gx)))
          (declare (type u32 texels blocks-x invocs groups gx gy))
          (host-vkp-put32 at texels)
          (host-vkp-put32 (+ at 12) width)
          (host-vkp-put32 (+ at 16) blocks-x)
          (host-vkp-put32 (+ at 24) (* 64 gx))
          (host-vkp-put32 (+ at 28) flags)
          (host-vkp-put32 (+ at 32) bw)
          (host-vkp-put32 (+ at 36) bh)
          (present-end-pass p)
          (host-vkp-compute-dispatch pipe at 0 0 gx gy 1)
          (+ at (* 4 *detile-dst*))))))

(defun texdec-dispatch (p kind at width height)
  "run GPU compute decoder KIND over the block at AT (DETILE-RESERVE) for WIDTH x HEIGHT texels -> dst offset or #xFFFFFFFF"
  (declare (type present p) (type u32 kind at width height))
  (let ((dim (if (= kind +texdec-e5b9g9r9+) 1 4)))
    (declare (type u32 dim))
    (texdec-dispatch-block p kind at width height dim dim 0)))

(defun texdec-close (p)
  "destroy all cached block-decode compute pipelines"
  (declare (type present p))
  (dotimes (k +texdec-count+)
    (unless (= (aref *texdec-pipes* k) 0)
      (host-vk-destroy-pipeline (pr-device p) (aref *texdec-pipes* k) 0)
      (setf (aref *texdec-pipes* k) 0)))
  nil)
