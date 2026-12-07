;;;; texdec.lisp - GPU compute decode shaders for block-compressed textures (BC1..BC5), written through SX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; When the host GPU lacks native support for a block-compressed format,
;;;; these compute shaders decode linear rows of blocks into packed texels in
;;;; the upload buffer (the same set 1 binding 2 storage buffer layout as
;;;; detile.lisp, 64 invocations per workgroup), ready for
;;;; host-vkp-texture-copy.
;;;;
;;;; Each decoder is written in SX (sx.lisp) using 32-bit integer arithmetic
;;;; following [KHDF13] ("S3TC Compressed Texture Image Formats", "RGTC
;;;; Compressed Texture Image Formats") and matches src/core/bc.lisp's
;;;; exact rational equations.
;;;;
;;;; Parameter block at dynamic offset AT (words):
;;;;   0  texel count (width * height)
;;;;   1  source blocks' first word (16)
;;;;   2  output texels' first word
;;;;   3  width in texels
;;;;   4  blocks per row ((width + 3) / 4)
;;;;   5  last valid source word index
;;;;   6  invocations per dispatch row (64 * gx)
;;;;   7  mode flags (bit 0: signed for BC4/BC5)

(in-package :present)

(defconstant +texdec-bc1+ 1)
(defconstant +texdec-bc2+ 2)
(defconstant +texdec-bc3+ 3)
(defconstant +texdec-bc4-unorm+ 4)
(defconstant +texdec-bc4-snorm+ 5)
(defconstant +texdec-bc5-unorm+ 6)
(defconstant +texdec-bc5-snorm+ 7)

(declaim (type (simple-array (unsigned-byte 64) (8)) *texdec-pipes*))
(defparameter *texdec-pipes* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

;;; ---- SX helpers for BC1..BC5 -------------------------------------------------------------------

(defun texdec-unorm8 (num den)
  "8-bit UNORM nearest NUM / DEN (half up), matching core:bc-unorm8"
  (declare (type u32 num den))
  (detile-div (sx (+ (* 510 num) den)) (sx (* 2 den))))

(defun texdec-bc1-ch (a b mx idx four)
  "one channel of a BC1 colour (A, B in 0..MX, IDX 0..3, FOUR 1 for 4-colour mode)"
  (declare (type u32 a b mx idx four))
  (let ((c0 (texdec-unorm8 a mx))
        (c1 (texdec-unorm8 b mx))
        (c2 (sx (if (= four 1)
                    (texdec-unorm8 (sx (+ (* 2 a) b)) (sx (* 3 mx)))
                    (texdec-unorm8 (sx (+ a b)) (sx (* 2 mx))))))
        (c3 (sx (if (= four 1)
                    (texdec-unorm8 (sx (+ a (* 2 b))) (sx (* 3 mx)))
                    0))))
    (declare (type u32 c0 c1 c2 c3))
    (sx (if (= idx 0) c0 (if (= idx 1) c1 (if (= idx 2) c2 c3))))))

(defun texdec-bc1-rgb (w0 idx force-four)
  "packed RGBA8 of BC1 endpoints W0 and 2-bit index IDX (FORCE-FOUR 1 for BC2/BC3)"
  (declare (type u32 w0 idx force-four))
  (let* ((c0 (sx (logand w0 #xFFFF)))
         (c1 (sx (logand (lsr w0 16) #xFFFF)))
         (four (sx (if (or (= force-four 1) (> c0 c1)) 1 0)))
         (r (texdec-bc1-ch (sx (logand (lsr c0 11) 31)) (sx (logand (lsr c1 11) 31)) (sx-const 31) idx four))
         (g (texdec-bc1-ch (sx (logand (lsr c0 5) 63)) (sx (logand (lsr c1 5) 63)) (sx-const 63) idx four))
         (b (texdec-bc1-ch (sx (logand c0 31)) (sx (logand c1 31)) (sx-const 31) idx four))
         (rgba (sx (logior r (ash g 8) (ash b 16) (sx-const #xFF000000)))))
    (declare (type u32 c0 c1 four r g b rgba))
    (sx (if (and (= four 0) (= idx 3)) 0 rgba))))

(defun texdec-bc3-alpha (alo ahi tidx)
  "8-bit alpha of BC3 alpha block ALO, AHI for texel index TIDX (0..15)"
  (declare (type u32 alo ahi tidx))
  (let* ((a0 (sx (logand alo 255)))
         (a1 (sx (logand (lsr alo 8) 255)))
         (bitpos (sx (+ 16 (* 3 tidx))))
         (k (sx (if (< bitpos 32)
                    (logand (logior (lsr alo bitpos)
                                    (if (> bitpos 29) (shl ahi (- 32 bitpos)) 0))
                            7)
                    (logand (lsr ahi (- bitpos 32)) 7))))
         (v8 (texdec-unorm8 (sx (+ (* (- 8 k) a0) (* (- k 1) a1))) (sx-const (* 7 255))))
         (v6 (texdec-unorm8 (sx (+ (* (- 6 k) a0) (* (- k 1) a1))) (sx-const (* 5 255)))))
    (declare (type u32 a0 a1 bitpos k v8 v6))
    (sx (if (= k 0) a0
            (if (= k 1) a1
                (if (> a0 a1) v8
                    (if (< k 6) v6 (if (= k 6) 0 255))))))))

(defun texdec-bc4-unorm (lo hi tidx)
  "16-bit UNORM of BC4 block LO, HI for texel index TIDX (0..15)"
  (declare (type u32 lo hi tidx))
  (let* ((a0 (sx (logand lo 255)))
         (a1 (sx (logand (lsr lo 8) 255)))
         (bitpos (sx (+ 16 (* 3 tidx))))
         (k (sx (if (< bitpos 32)
                    (logand (logior (lsr lo bitpos)
                                    (if (> bitpos 29) (shl hi (- 32 bitpos)) 0))
                            7)
                    (logand (lsr hi (- bitpos 32)) 7))))
         (v8 (detile-div (sx (+ (* 257 (+ (* (- 8 k) a0) (* (- k 1) a1))) 3)) (sx-const 7)))
         (v6 (detile-div (sx (+ (* 257 (+ (* (- 6 k) a0) (* (- k 1) a1))) 2)) (sx-const 5))))
    (declare (type u32 a0 a1 bitpos k v8 v6))
    (sx (if (= k 0) (* a0 257)
            (if (= k 1) (* a1 257)
                (if (> a0 a1) v8
                    (if (< k 6) v6 (if (= k 6) 0 65535))))))))

(defun texdec-bc4-snorm-scale (num den)
  "signed NUM / (127 * DEN) rounded symmetrically to 16-bit SNORM (low 16 bits)"
  (declare (type u32 num den))
  (let* ((neg (sx (< num 0)))
         (mag (sx (if neg (- num) num)))
         (d (sx (* 127 den)))
         (v (detile-div (sx (+ (* mag 32767) (lsr d 1))) d)))
    (declare (type u32 neg mag d v))
    (sx (logand (if neg (- v) v) #xFFFF))))

(defun texdec-bc4-snorm (lo hi tidx)
  "16-bit SNORM (low 16 bits) of BC4 block LO, HI for texel index TIDX (0..15)"
  (declare (type u32 lo hi tidx))
  (let* ((r0 (sx (logand lo 255)))
         (r1 (sx (logand (lsr lo 8) 255)))
         (s0 (sx (max -127 (if (>= r0 128) (- r0 256) r0))))
         (s1 (sx (max -127 (if (>= r1 128) (- r1 256) r1))))
         (bitpos (sx (+ 16 (* 3 tidx))))
         (k (sx (if (< bitpos 32)
                    (logand (logior (lsr lo bitpos)
                                    (if (> bitpos 29) (shl hi (- 32 bitpos)) 0))
                            7)
                    (logand (lsr hi (- bitpos 32)) 7))))
         (v0 (texdec-bc4-snorm-scale s0 (sx-const 1)))
         (v1 (texdec-bc4-snorm-scale s1 (sx-const 1)))
         (v8 (texdec-bc4-snorm-scale (sx (+ (* (- 8 k) s0) (* (- k 1) s1))) (sx-const 7)))
         (v6 (texdec-bc4-snorm-scale (sx (+ (* (- 6 k) s0) (* (- k 1) s1))) (sx-const 5))))
    (declare (type u32 r0 r1 s0 s1 bitpos k v0 v1 v8 v6))
    (sx (if (= k 0) v0
            (if (= k 1) v1
                (if (> s0 s1) v8
                    (if (< k 6) v6 (if (= k 6) #x8001 #x7FFF))))))))

;;; ---- compute shader builders -------------------------------------------------------------------

(defun texdec-src-word (idx)
  "read word IDX of the source buffer, clamped to param 5"
  (declare (type u32 idx))
  (sx (param (min (+ (param 1) idx) (param 5)))))

(defun texdec-emit-body (kind)
  "emit the SPIR-V compute body for codec KIND (+TEXDEC-BC1+ .. +TEXDEC-BC5-SNORM+)"
  (declare (type u32 kind))
  (let* ((w (sx (+ (sx-gid 0) (* (sx-gid 1) (param 6)))))
         (merge (sx-when-begin (sx (< w (param 0)))))
         (x (detile-rem w (sx (param 3))))
         (y (detile-div w (sx (param 3))))
         (bx (sx (lsr x 2)))
         (by (sx (lsr y 2)))
         (tidx (sx (logior (ash (logand y 3) 2) (logand x 3))))
         (bidx (sx (+ (* by (param 4)) bx))))
    (declare (type u32 w merge x y bx by tidx bidx))
    (cond
      ((= kind +texdec-bc1+)
       (let* ((w0 (texdec-src-word (sx (ash bidx 1))))
              (w1 (texdec-src-word (sx (+ (ash bidx 1) 1))))
              (idx (sx (logand (lsr w1 (ash tidx 1)) 3))))
         (declare (type u32 w0 w1 idx))
         (detile-store (sx (+ (param 2) w)) (texdec-bc1-rgb w0 idx (sx-const 0)))))
      ((= kind +texdec-bc2+)
       (let* ((a0 (texdec-src-word (sx (ash bidx 2))))
              (a1 (texdec-src-word (sx (+ (ash bidx 2) 1))))
              (w0 (texdec-src-word (sx (+ (ash bidx 2) 2))))
              (w1 (texdec-src-word (sx (+ (ash bidx 2) 3))))
              (idx (sx (logand (lsr w1 (ash tidx 1)) 3)))
              (rgb (sx (logand (texdec-bc1-rgb w0 idx (sx-const 1)) #xFFFFFF)))
              (a4 (sx (if (< tidx 8) (logand (lsr a0 (ash tidx 2)) 15) (logand (lsr a1 (ash (- tidx 8) 2)) 15))))
              (a8 (sx (* 17 a4))))
         (declare (type u32 a0 a1 w0 w1 idx rgb a4 a8))
         (detile-store (sx (+ (param 2) w)) (sx (logior rgb (ash a8 24))))))
      ((= kind +texdec-bc3+)
       (let* ((a0 (texdec-src-word (sx (ash bidx 2))))
              (a1 (texdec-src-word (sx (+ (ash bidx 2) 1))))
              (w0 (texdec-src-word (sx (+ (ash bidx 2) 2))))
              (w1 (texdec-src-word (sx (+ (ash bidx 2) 3))))
              (idx (sx (logand (lsr w1 (ash tidx 1)) 3)))
              (rgb (sx (logand (texdec-bc1-rgb w0 idx (sx-const 1)) #xFFFFFF)))
              (a8 (texdec-bc3-alpha a0 a1 tidx)))
         (declare (type u32 a0 a1 w0 w1 idx rgb a8))
         (detile-store (sx (+ (param 2) w)) (sx (logior rgb (ash a8 24))))))
      ((or (= kind +texdec-bc4-unorm+) (= kind +texdec-bc4-snorm+))
       ;; 16-bit R16 output: one 32-bit word per texel (low 16 bits) or packed by caller
       (let* ((lo (texdec-src-word (sx (ash bidx 1))))
              (hi (texdec-src-word (sx (+ (ash bidx 1) 1))))
              (v (if (= kind +texdec-bc4-snorm+)
                     (texdec-bc4-snorm lo hi tidx)
                     (texdec-bc4-unorm lo hi tidx))))
         (declare (type u32 lo hi v))
         (detile-store (sx (+ (param 2) w)) v)))
      ((or (= kind +texdec-bc5-unorm+) (= kind +texdec-bc5-snorm+))
       (let* ((rlo (texdec-src-word (sx (ash bidx 2))))
              (rhi (texdec-src-word (sx (+ (ash bidx 2) 1))))
              (glo (texdec-src-word (sx (+ (ash bidx 2) 2))))
              (ghi (texdec-src-word (sx (+ (ash bidx 2) 3))))
              (rv (if (= kind +texdec-bc5-snorm+) (texdec-bc4-snorm rlo rhi tidx) (texdec-bc4-unorm rlo rhi tidx)))
              (gv (if (= kind +texdec-bc5-snorm+) (texdec-bc4-snorm glo ghi tidx) (texdec-bc4-unorm glo ghi tidx))))
         (declare (type u32 rlo rhi glo ghi rv gv))
         (detile-store (sx (+ (param 2) w)) (sx (logior rv (ash gv 16)))))))
    (sx-when-end merge))
  nil)

(defun texdec-build-module (kind)
  "build the SPIR-V compute module for codec KIND into *PRESENT-SPV* -> word count in *PRESENT-SPV-WORDS*"
  (declare (type u32 kind))
  (detile-begin)
  (texdec-emit-body kind)
  (sx-end)
  (isa.spirv:spv-finish *present-spv* *present-spv-words* #x00010000))

(defun texdec-dispatch (p kind at width height)
  "run the GPU compute decoder KIND over the block at AT (DETILE-RESERVE) for WIDTH x HEIGHT texels -> dst offset or #xFFFFFFFF"
  (declare (type present p) (type u32 kind at width height))
  (when (or (< kind 1) (> kind 7)) (return-from texdec-dispatch #xFFFFFFFF))
  (when (= (aref *texdec-pipes* kind) 0)
    (detile-begin)
    (texdec-emit-body kind)
    (setf (aref *texdec-pipes* kind) (detile-pipeline-of p)))
  (let ((pipe (aref *texdec-pipes* kind)))
    (declare (type u64 pipe))
    (if (= pipe 0)
        #xFFFFFFFF
        (let* ((texels (* width height))
               (blocks-x (floor (+ width 3) 4))
               (groups (floor (+ (max 1 texels) 63) 64))
               (gx (min groups 32768))
               (gy (floor (+ groups gx -1) gx)))
          (declare (type u32 texels blocks-x groups gx gy))
          (host-vkp-put32 at texels)
          (host-vkp-put32 (+ at 12) width)
          (host-vkp-put32 (+ at 16) blocks-x)
          (host-vkp-put32 (+ at 24) (* 64 gx))
          (host-vkp-put32 (+ at 28) 0)
          (present-end-pass p)
          (host-vkp-compute-dispatch pipe at 0 0 gx gy 1)
          (+ at (* 4 *detile-dst*))))))

(defun texdec-close (p)
  "destroy all cached block-decode compute pipelines"
  (declare (type present p))
  (dotimes (k 8)
    (unless (= (aref *texdec-pipes* k) 0)
      (host-vk-destroy-pipeline (pr-device p) (aref *texdec-pipes* k) 0)
      (setf (aref *texdec-pipes* k) 0)))
  nil)
