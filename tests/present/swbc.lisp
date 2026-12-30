;;;; swbc.lisp - GPU-free regression test: decode-once BC1/BC2/BC3/BC4/BC5/BC7 software sampling parity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defconstant +bc-argb+ (texfmt-code isa.rsx::rsx-surf-a8r8g8b8))
(defconstant +bc-z24s8+ (texfmt-code isa.rsx::rsx-surf-z24s8))
(defconstant +bc-fmt-bc1+ (texfmt-code isa.rsx::rsx-tex-dxt1))
(defconstant +bc-fmt-bc2+ (texfmt-code isa.rsx::rsx-tex-dxt23))
(defconstant +bc-fmt-bc3+ (texfmt-code isa.rsx::rsx-tex-dxt45))
(defconstant +bc-fmt-bc4+ (texfmt-code core::swbc-bc4))
(defconstant +bc-fmt-bc4s+ (texfmt-code core::swbc-bc4-snorm))
(defconstant +bc-fmt-bc5+ (texfmt-code core::swbc-bc5))
(defconstant +bc-fmt-bc5s+ (texfmt-code core::swbc-bc5-snorm))
(defconstant +bc-fmt-bc7+ (texfmt-code core::swbc-bc7))

(defconstant +bc-color-at+ #x10000)
(defconstant +bc-depth-at+ #x20000)
(defconstant +bc-tex-at+   #x30000)

(defvar *bc-g* (make-gfx))
(defparameter *bc-bad* 0)

(defun present-sw-program-begin (gfx)
  (declare (ignore gfx))
  (setq *sw-varying-mask* 1 *sw-fs-kills* 0 *sw-fs-writes-depth* 0)
  (setf (aref *sw-varying-interp* 0) (gfx-code shade-interp smooth))
  1)

(defun present-sw-vertex (gfx w v)
  (declare (ignore gfx))
  (let ((right (aref #(0 1 0 0 1 1) v)) (low (aref #(0 0 1 1 0 1) v)))
    (setf (sw-vs-out w 0 0) (if (= right 1) 1.0 -1.0)
          (sw-vs-out w 0 1) (if (= low 1) 1.0 -1.0)
          (sw-vs-out w 0 2) 0.5
          (sw-vs-out w 0 3) 1.0
          (sw-vs-out w 1 0) (float right 1.0)
          (sw-vs-out w 1 1) (float low 1.0)
          (sw-vs-out w 1 2) 0.0
          (sw-vs-out w 1 3) 1.0))
  nil)

(defun present-sw-fragment (w)
  (let ((texel (present-sw-sample 0 (sw-fs-in w 0 0) (sw-fs-in w 0 1) (gfx-code shade-lod explicit) 0
                                  (vec4-bits 0 0 0 0) (vec4-bits 0 0 0 0))))
    (dotimes (c 4) (setf (sw-fs-out w 0 c) (bits-f32 (vec4-ref texel c)))))
  1)

(defun bc-write-le32 (ea w)
  (mem-write 8 ea (ldb (byte 8 0) w))
  (mem-write 8 (+ ea 1) (ldb (byte 8 8) w))
  (mem-write 8 (+ ea 2) (ldb (byte 8 16) w))
  (mem-write 8 (+ ea 3) (ldb (byte 8 24) w)))

(defun bc-lcg (s)
  (logand (+ (* s 1664525) 1013904223) #xFFFFFFFF))

(defun bc-fill-blocks (addr nblocks bbytes seed mode-bc7)
  (let ((s seed))
    (dotimes (b nblocks)
      (let ((ea (+ addr (* b bbytes))))
        (setq s (bc-lcg s))
        (let ((w0 s))
          (when mode-bc7
            ;; Cycle valid BC7 modes (0, 1, 3, 6, 7) via low byte
            (let ((m (aref #(1 2 8 64 128) (mod b 5))))
              (setq w0 (logior (logand w0 #xFFFFFF00) m))))
          (bc-write-le32 ea w0))
        (setq s (bc-lcg s))
        (bc-write-le32 (+ ea 4) s)
        (when (> bbytes 8)
          (setq s (bc-lcg s))
          (bc-write-le32 (+ ea 8) s)
          (setq s (bc-lcg s))
          (bc-write-le32 (+ ea 12) s))))))

(defun bc-bind-unit0 (fmt layout w h pitch)
  (let ((gfx *bc-g*))
    (setf (gs texture 0 enable) 1 (gs texture 0 kind) (gfx-code texture-kind d2)
          (gs texture 0 format) fmt (gs texture 0 address) +bc-tex-at+
          (gs texture 0 layout) layout (gs texture 0 pitch) pitch
          (gs texture 0 width) w (gs texture 0 height) h (gs texture 0 depth) 1
          (gs texture 0 levels) 1 (gs texture 0 border) 0 (gs texture 0 unnormalized) 0
          (gs texture 0 control) 0
          (gs texture 0 swizzle-r) (gfx-code component-swizzle r)
          (gs texture 0 swizzle-g) (gfx-code component-swizzle g)
          (gs texture 0 swizzle-b) (gfx-code component-swizzle b)
          (gs texture 0 swizzle-a) (gfx-code component-swizzle a)
          (gs sampler 0 min-filter) (gfx-code filter nearest)
          (gs sampler 0 mag-filter) (gfx-code filter nearest)
          (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode none)
          (gs sampler 0 address-u) (gfx-code address-mode clamp-to-edge)
          (gs sampler 0 address-v) (gfx-code address-mode clamp-to-edge)
          (gs sampler 0 address-w) (gfx-code address-mode clamp-to-edge))
    (sw-textures-take gfx)))

(defun bc-check-codec (name fmt layout w h seed)
  (let* ((codec (sw-codec-of fmt))
         (bbytes (sw-codec-bytes codec))
         (bw (ash (+ w 3) -2))
         (bh (ash (+ h 3) -2))
         (pitch (if (= layout (gfx-code texture-layout linear)) (* bw bbytes) 0))
         (wrong 0))
    (when (= codec 0)
      (incf *bc-bad*)
      (format t "FAIL ~A: sw-codec-of returned 0~%" name)
      (return-from bc-check-codec nil))
    (bc-fill-blocks +bc-tex-at+ (* bw bh) bbytes seed (= codec 8))
    (sw-bc-cache-reset)
    (bc-bind-unit0 fmt layout w h pitch)
    ;; Decode once into *sw-bc-pool*
    (let ((misses0 *sw-bc-cache-misses*)
          (hits0 *sw-bc-cache-hits*)
          (blks0 *sw-bc-blocks-decoded*))
      (present-sw-bc-prepare)
      (unless (and (= (aref *sw-tx-bc-valid* 0) 1)
                   (= (- *sw-bc-cache-misses* misses0) 1)
                   (= (- *sw-bc-blocks-decoded* blks0) (* bw bh)))
        (incf *bc-bad*)
        (format t "FAIL ~A: cache miss/decode count mismatch~%" name))
      ;; Second prepare on unchanged texture must hit cache with 0 new blocks decoded
      (present-sw-bc-prepare)
      (unless (and (= (- *sw-bc-cache-hits* hits0) 1)
                   (= (- *sw-bc-blocks-decoded* blks0) (* bw bh)))
        (incf *bc-bad*)
        (format t "FAIL ~A: expected cache hit on repeat prepare~%" name)))
    ;; Compare every texel (cached decode-once vs uncached per-texel reference) bit-for-bit
    (dotimes (y h)
      (dotimes (x w)
        (setf (aref *sw-tx-bc-valid* 0) 1)
        (let ((got (present-sw-texel-value 0 0 x y 0 0)))
          (setf (aref *sw-tx-bc-valid* 0) 0)
          (let ((want (present-sw-texel-value 0 0 x y 0 0)))
            (unless (= got want)
              (incf wrong)
              (when (<= wrong 4)
                (format t "  MISMATCH ~A (~D,~D): got ~32,'0X want ~32,'0X~%" name x y got want)))))))
    (setf (aref *sw-tx-bc-valid* 0) 1)
    (incf *bc-bad* wrong)
    (format t "~:[FAIL~;OK  ~] ~A (~Dx~D, ~A): ~D mismatches~%"
            (= wrong 0) name w h
            (if (= layout (gfx-code texture-layout morton)) "morton" "linear") wrong)))

(defun bc-check-invalidation ()
  (bc-fill-blocks +bc-tex-at+ 4 8 #x12345678 nil)
  (sw-bc-cache-reset)
  (bc-bind-unit0 +bc-fmt-bc1+ (gfx-code texture-layout linear) 8 8 16)
  (present-sw-bc-prepare)
  (let ((before (present-sw-texel-value 0 0 1 1 0 0))
        (misses0 *sw-bc-cache-misses*))
    ;; Overwrite block 0 in guest RAM at same address
    (bc-write-le32 +bc-tex-at+ #x001FF800)
    (bc-write-le32 (+ +bc-tex-at+ 4) #x55555555)
    (present-sw-bc-prepare)
    (let ((after (present-sw-texel-value 0 0 1 1 0 0)))
      (setf (aref *sw-tx-bc-valid* 0) 0)
      (let ((ref (present-sw-texel-value 0 0 1 1 0 0)))
        (if (and (= (- *sw-bc-cache-misses* misses0) 1) (= after ref) (/= after before))
            (format t "OK   fingerprint invalidation on guest memory overwrite~%")
            (progn
              (incf *bc-bad*)
              (format t "FAIL fingerprint invalidation: misses=~D after=~32,'0X ref=~32,'0X~%"
                      (- *sw-bc-cache-misses* misses0) after ref)))))))

(defun bc-check-draw ()
  (let ((gfx *bc-g*))
    (setf (gs pass x) 0 (gs pass y) 0 (gs pass width) 8 (gs pass height) 8 (gs color-target count) 1
          (gs color-target 0 format) +bc-argb+ (gs attachment 0 address) +bc-color-at+ (gs attachment 0 pitch) 64
          (gs depth-target format) +bc-z24s8+ (gs depth-attachment address) +bc-depth-at+ (gs depth-attachment pitch) 64
          (gs blend 0 write-enable) 1 (gs blend 0 write-mask) 15 (gs blend 0 enable) 0
          (gs depth test) 0 (gs depth write) 0 (gs stencil test) 0
          (gs viewport 0 x) 0.0 (gs viewport 0 y) 0.0 (gs viewport 0 width) 8.0 (gs viewport 0 height) 8.0
          (gs viewport 0 min-depth) 0.0 (gs viewport 0 max-depth) 1.0
          (gs scissor 0 x) 0 (gs scissor 0 y) 0 (gs scissor 0 width) 8 (gs scissor 0 height) 8
          (gs primitive topology) (gfx-code topology triangle-list) (gs draw kind) (gfx-code draw-kind direct)
          (gs draw first) 0 (gs draw count) 6 (gs draw instances) 1)
    (gfx-clear gfx 3 0 0.0 0.0 0.0 1.0 1.0 0 0 0 8 8)
    (present-sw-clear gfx)
    (bc-fill-blocks +bc-tex-at+ 4 16 #xCAFEBABE nil)
    (bc-bind-unit0 +bc-fmt-bc3+ (gfx-code texture-layout linear) 8 8 32)
    (sw-bc-cache-reset)
    (let ((misses0 *sw-bc-cache-misses*)
          (hits0 *sw-bc-cache-hits*))
      (present-sw-draw gfx)
      (let ((px0 (present-sw-surface-pixel +bc-color-at+ 2 5)))
        ;; Second draw reuses cached decoded BC3 texture
        (present-sw-draw gfx)
        (let ((px1 (present-sw-surface-pixel +bc-color-at+ 2 5)))
          (if (and (= px0 px1)
                   (= (- *sw-bc-cache-misses* misses0) 1)
                   (= (- *sw-bc-cache-hits* hits0) 1))
              (format t "OK   present-sw-draw BC3 end-to-end (miss=1 hit=1 px=~8,'0X)~%" px0)
              (progn
                (incf *bc-bad*)
                (format t "FAIL present-sw-draw BC3: miss=~D hit=~D px0=~8,'0X px1=~8,'0X~%"
                        (- *sw-bc-cache-misses* misses0) (- *sw-bc-cache-hits* hits0) px0 px1))))))))

(defun swbc-run ()
  (let ((lin (gfx-code texture-layout linear))
        (mor (gfx-code texture-layout morton)))
    (bc-check-codec "BC1-linear"       +bc-fmt-bc1+  lin 8 8 #x1001)
    (bc-check-codec "BC1-morton"       +bc-fmt-bc1+  mor 8 8 #x1002)
    (bc-check-codec "BC1-nonmult4"     +bc-fmt-bc1+  lin 6 6 #x1003)
    (bc-check-codec "BC2-linear"       +bc-fmt-bc2+  lin 8 8 #x2001)
    (bc-check-codec "BC3-linear"       +bc-fmt-bc3+  lin 8 8 #x3001)
    (bc-check-codec "BC3-morton"       +bc-fmt-bc3+  mor 8 8 #x3002)
    (bc-check-codec "BC4-unorm-linear" +bc-fmt-bc4+  lin 8 8 #x4001)
    (bc-check-codec "BC4-snorm-linear" +bc-fmt-bc4s+ lin 8 8 #x4002)
    (bc-check-codec "BC5-unorm-linear" +bc-fmt-bc5+  lin 8 8 #x5001)
    (bc-check-codec "BC5-snorm-linear" +bc-fmt-bc5s+ lin 8 8 #x5002)
    (bc-check-codec "BC7-linear"       +bc-fmt-bc7+  lin 8 8 #x7001)
    (bc-check-codec "BC7-morton"       +bc-fmt-bc7+  mor 8 8 #x7002)
    (bc-check-invalidation)
    (bc-check-draw))
  (when (> *bc-bad* 0) (error "present_sw_bc: ~D failures" *bc-bad*)))

(present-open 8 8 2)
(swbc-run)
