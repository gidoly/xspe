;;;; cmdstate.lisp - the command buffer's lists of viewports and scissors, its other dynamic state and its own fields.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_cmd.c and nvn_draw.c ([SCARLETNX]).
;;;;
;;;; Each setter writes the 3D engine's methods for the state that
;;;; ScarletNX records for it: the viewports, scissors, depth ranges and
;;;; swizzles from a first index; the depth bounds (the switch, and the two
;;;; bounds only when it is on); the depth clamp (the clip control's pixel
;;;; clamps and its geometry clip: XY only when on, XYZ when off); the sample
;;;; mask in the four masks of a pixel's quad; the provoking vertex, the patch
;;;; size and the tessellation levels; the render enable and its condition;
;;;; conservative raster; and the subpixel precision bias, the snap grid's
;;;; precision of each of the 16 viewports.
;;;;
;;;; The hints of the hardware that ScarletNX records nothing for write
;;;; nothing here too: color reduction, ZCull's criteria, data, compression
;;;; and decompression, the tiled cache, the subtile size, the shader scratch
;;;; memory, the compute workload priority, the recording and compute overlap
;;;; modes, and the discards (a discarded target keeps its contents, which is
;;;; one of the results that a discard allows). A geometry processing mode
;;;; other than 0 is said once.
;;;;
;;;; GM20B's class has no method for the conservative raster dilation, the
;;;; coverage modulation table, the shading rate image and its palette, or the
;;;; program subroutines: each one is said once and has no effect.
;;;;
;;;; The copy strides, the memory callback and its data, and the switches of
;;;; the two memory callbacks are fields of the command buffer (defs.lisp).
;;;; The copies of copy.lisp read the row stride. The callback is kept for
;;;; its getter: a command buffer that runs out of memory says so
;;;; (emit.lisp), and does not call it.

(in-package :sys.nx.nvn)

(defun nvn-list-ok (first n what)
  "1 when the list of N from FIRST is in the 16 viewports (N > 0), else 0 (said once)"
  (declare (type (signed-byte 32) first n) (type (unsigned-byte 32) what))
  (if (and (> n 0) (>= first 0) (< first 16) (<= n (- 16 first)))
      1
      (progn
        (strongly (machine)
          (when (nvn-refuse 47)
            (say-on 0 "nvn: a list of " (udec (wrap 32 n)) " from " (udec (wrap 32 first)))
            (case what
              (0 (say-on 0 " viewports"))
              (1 (say-on 0 " scissors"))
              (2 (say-on 0 " depth ranges"))
              (otherwise (say-on 0 " viewport swizzles")))
            (say 0 ", outside the 16 viewports: not set")))
        0)))

;;; ---- viewports, scissors, depth ranges, swizzles ---------------------------------------------------------------

(defun nvn-cmd-set-viewport-index (cb i xb yb wb hb)
  "viewport I from the IEEE single bit patterns XB YB WB HB (an NVNviewport)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) i xb yb wb hb))
  (let* ((upper-left (nvn-cb-origin-upper-left-p cb))
         (slot (nvn-rec-prepare cb))
         (vidx (+ (ash slot 4) (logand i 15)))
         (vbit (ash 1 (logand i 15))))
    (declare (type (unsigned-byte 32) slot vidx vbit))
    (nvn-rec-sync-origin slot upper-left)
    (let ((vmask (aref *nvn-rec-vp-valid* slot)))
      (declare (type (unsigned-byte 16) vmask))
      (when (and (/= (logand vmask vbit) 0)
                 (= (aref *nvn-rec-vp-x* vidx) xb)
                 (= (aref *nvn-rec-vp-y* vidx) yb)
                 (= (aref *nvn-rec-vp-w* vidx) wb)
                 (= (aref *nvn-rec-vp-h* vidx) hb))
        (return-from nvn-cmd-set-viewport-index nil))
      (let* ((sx (* 0.5 (bits-f32 wb)))
             (half-h (* 0.5 (bits-f32 hb)))
             (sy (if upper-left (- half-h) half-h))
             (tx (+ (bits-f32 xb) sx))
             (ty (+ (bits-f32 yb) half-h))
             (x (fcvt-to-int :f32 :rtz xb 0 #xFFFF))
             (y (fcvt-to-int :f32 :rtz yb 0 #xFFFF))
             (w (min (- #xFFFF x) (fcvt-to-int :f32 :rtz wb 0 #xFFFF)))
             (h (min (- #xFFFF y) (fcvt-to-int :f32 :rtz hb 0 #xFFFF))))
        (declare (type single-float sx half-h sy tx ty) (type (unsigned-byte 32) x y w h))
        (when (with-nvn-emit-batch (cb 10)
                (put-2 +nvn-sub-3d+ (mxr :3d set-viewport-scale-x i) (f32-bits sx) (f32-bits sy))
                (put-2 +nvn-sub-3d+ (mxr :3d set-viewport-offset-x i) (f32-bits tx) (f32-bits ty))
                (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-horizontal i) (logior x (ash w 16)))
                (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-vertical i) (logior y (ash h 16))))
          (setf (aref *nvn-rec-vp-x* vidx) xb
                (aref *nvn-rec-vp-y* vidx) yb
                (aref *nvn-rec-vp-w* vidx) wb
                (aref *nvn-rec-vp-h* vidx) hb
                (aref *nvn-rec-vp-valid* slot) (logior vmask vbit))))))
  nil)

(defun nvn-cmd-set-viewports (cb first n v)
  "viewports FIRST.. from N NVNviewports {x, y, w, h} (16 bytes each) at V"
  (declare (type (unsigned-byte 64) cb v) (type (signed-byte 32) first n))
  (when (= (nvn-list-ok first n 0) 1)
    (let* ((upper-left (nvn-cb-origin-upper-left-p cb))
           (slot (nvn-rec-prepare cb)))
      (declare (type (unsigned-byte 32) slot))
      (nvn-rec-sync-origin slot upper-left)
      (let* ((valid (aref *nvn-rec-valid* slot))
             (need-en (= (logand valid 4) 0))
             (max-w (+ (if need-en 1 0) (* 10 (wrap 32 n)))))
        (declare (type (unsigned-byte 32) valid max-w))
        (when (with-nvn-emit-batch (cb max-w)
                (when need-en
                  (put-imm +nvn-sub-3d+ (mxr :3d set-viewport-scale-offset) 1))
                (dotimes (k n)
                  (let* ((at (+ v (* 16 k)))
                         (i (wrap 32 (+ first k)))
                         (xb (nr32 at))
                         (yb (nr32 (+ at 4)))
                         (wb (nr32 (+ at 8)))
                         (hb (nr32 (+ at 12)))
                         (vidx (+ (ash slot 4) (logand i 15)))
                         (vmask (aref *nvn-rec-vp-valid* slot))
                         (vbit (ash 1 (logand i 15))))
                    (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) i xb yb wb hb vidx vbit)
                             (type (unsigned-byte 16) vmask))
                    (unless (and (/= (logand vmask vbit) 0)
                                 (= (aref *nvn-rec-vp-x* vidx) xb)
                                 (= (aref *nvn-rec-vp-y* vidx) yb)
                                 (= (aref *nvn-rec-vp-w* vidx) wb)
                                 (= (aref *nvn-rec-vp-h* vidx) hb))
                      (let* ((sx (* 0.5 (bits-f32 wb)))
                             (half-h (* 0.5 (bits-f32 hb)))
                             (sy (if upper-left (- half-h) half-h))
                             (tx (+ (bits-f32 xb) sx))
                             (ty (+ (bits-f32 yb) half-h))
                             (x (fcvt-to-int :f32 :rtz xb 0 #xFFFF))
                             (y (fcvt-to-int :f32 :rtz yb 0 #xFFFF))
                             (w (min (- #xFFFF x) (fcvt-to-int :f32 :rtz wb 0 #xFFFF)))
                             (h (min (- #xFFFF y) (fcvt-to-int :f32 :rtz hb 0 #xFFFF))))
                        (declare (type single-float sx half-h sy tx ty) (type (unsigned-byte 32) x y w h))
                        (put-2 +nvn-sub-3d+ (mxr :3d set-viewport-scale-x i) (f32-bits sx) (f32-bits sy))
                        (put-2 +nvn-sub-3d+ (mxr :3d set-viewport-offset-x i) (f32-bits tx) (f32-bits ty))
                        (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-horizontal i) (logior x (ash w 16)))
                        (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-vertical i) (logior y (ash h 16))))))))
          ;; Fast-path batch succeeded: now update cached viewport state
          (when need-en
            (setf (aref *nvn-rec-valid* slot) (logior valid 4)))
          (let ((vmask (aref *nvn-rec-vp-valid* slot)))
            (declare (type (unsigned-byte 16) vmask))
            (dotimes (k n)
              (let* ((at (+ v (* 16 k)))
                     (i (wrap 32 (+ first k)))
                     (vidx (+ (ash slot 4) (logand i 15))))
                (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) i vidx))
                (setf (aref *nvn-rec-vp-x* vidx) (nr32 at)
                      (aref *nvn-rec-vp-y* vidx) (nr32 (+ at 4))
                      (aref *nvn-rec-vp-w* vidx) (nr32 (+ at 8))
                      (aref *nvn-rec-vp-h* vidx) (nr32 (+ at 12)))
                (setq vmask (logior vmask (ash 1 (logand i 15))))))
            (setf (aref *nvn-rec-vp-valid* slot) vmask))))))
  nil)

(defun nvn-cmd-set-scissors (cb first n rects)
  "scissors FIRST.. from N rectangles {x, y, w, h} (4 integers each) at RECTS"
  (declare (type (unsigned-byte 64) cb rects) (type (signed-byte 32) first n))
  (when (= (nvn-list-ok first n 1) 1)
    (let ((slot (nvn-rec-prepare cb)))
      (declare (type (unsigned-byte 32) slot))
      (when (with-nvn-emit-batch (cb (* 5 (wrap 32 n)))
              (dotimes (k n)
                (let* ((at (+ rects (* 16 k)))
                       (i (wrap 32 (+ first k)))
                       (x (sext 32 (nr32 at)))
                       (y (sext 32 (nr32 (+ at 4))))
                       (xe (+ (the (signed-byte 64) x) (sext 32 (nr32 (+ at 8)))))
                       (ye (+ (the (signed-byte 64) y) (sext 32 (nr32 (+ at 12)))))
                       (x0 (min #xFFFF (max 0 x)))
                       (y0 (min #xFFFF (max 0 y)))
                       (x1 (min #xFFFF (max 0 xe)))
                       (y1 (min #xFFFF (max 0 ye)))
                       (sh (logior (logand x0 #xFFFF) (ash (logand x1 #xFFFF) 16)))
                       (sv (logior (logand y0 #xFFFF) (ash (logand y1 #xFFFF) 16)))
                       (sidx (+ (ash slot 4) (logand i 15)))
                       (smask (aref *nvn-rec-sc-valid* slot))
                       (sbit (ash 1 (logand i 15))))
                  (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) i x0 y0 x1 y1 sh sv sidx sbit)
                           (type (unsigned-byte 16) smask) (type (signed-byte 32) x y) (type (signed-byte 64) xe ye))
                  (unless (and (/= (logand smask sbit) 0)
                               (= (aref *nvn-rec-sc-h* sidx) sh)
                               (= (aref *nvn-rec-sc-v* sidx) sv))
                    (put-imm +nvn-sub-3d+ (mxr :3d set-scissor-enable i) 1)
                    (put-1 +nvn-sub-3d+ (mxr :3d set-scissor-horizontal i) sh)
                    (put-1 +nvn-sub-3d+ (mxr :3d set-scissor-vertical i) sv)))))
        (let ((smask (aref *nvn-rec-sc-valid* slot)))
          (declare (type (unsigned-byte 16) smask))
          (dotimes (k n)
            (let* ((at (+ rects (* 16 k)))
                   (i (wrap 32 (+ first k)))
                   (x (sext 32 (nr32 at)))
                   (y (sext 32 (nr32 (+ at 4))))
                   (xe (+ (the (signed-byte 64) x) (sext 32 (nr32 (+ at 8)))))
                   (ye (+ (the (signed-byte 64) y) (sext 32 (nr32 (+ at 12)))))
                   (x0 (min #xFFFF (max 0 x)))
                   (y0 (min #xFFFF (max 0 y)))
                   (x1 (min #xFFFF (max 0 xe)))
                   (y1 (min #xFFFF (max 0 ye)))
                   (sidx (+ (ash slot 4) (logand i 15))))
              (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) i x0 y0 x1 y1 sidx)
                       (type (signed-byte 32) x y) (type (signed-byte 64) xe ye))
              (setf (aref *nvn-rec-sc-h* sidx) (logior (logand x0 #xFFFF) (ash (logand x1 #xFFFF) 16))
                    (aref *nvn-rec-sc-v* sidx) (logior (logand y0 #xFFFF) (ash (logand y1 #xFFFF) 16)))
              (setq smask (logior smask (ash 1 (logand i 15))))))
          (setf (aref *nvn-rec-sc-valid* slot) smask)))))
  nil)

(defun nvn-cmd-set-depth-ranges (cb first n ranges)
  "the depth ranges of viewports FIRST.. from N NVNdepthRanges {near, far} (2 floats each) at RANGES, as
   state.lisp's nvn-cmd-set-depth-range sets viewport 0's"
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) first n))
  (when (= (nvn-list-ok first n 2) 1)
    (let* ((from0 (nvn-cb-depth-zero-p cb))
           (slot (nvn-rec-prepare cb)))
      (declare (type (unsigned-byte 32) slot))
      (nvn-rec-sync-depth-mode slot from0)
      (let* ((valid (aref *nvn-rec-valid* slot))
             (need-z (= (logand valid 8) 0)))
        (declare (type (unsigned-byte 32) valid))
        (when (with-nvn-emit-batch (cb (+ 1 (* 8 (wrap 32 n))))
                (when need-z
                  (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-z-clip)
                         (if from0
                             (mxv :3d set-viewport-z-clip range zero-to-positive-w)
                             (mxv :3d set-viewport-z-clip range negative-w-to-positive-w))))
                (dotimes (k n)
                  (let* ((i (wrap 32 (+ first k)))
                         (nf (bits-f32 (nr32 (+ ranges (* 8 k)))))
                         (ff (bits-f32 (nr32 (+ ranges (* 8 k) 4))))
                         (sz (if from0 (- ff nf) (* 0.5 (- ff nf))))
                         (tz (if from0 nf (* 0.5 (+ ff nf)))))
                    (declare (type (unsigned-byte 32) i) (type single-float nf ff sz tz))
                    (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-scale-z i) (f32-bits sz))
                    (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-offset-z i) (f32-bits tz))
                    (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-min-z i) (f32-bits (if (< nf ff) nf ff)))
                    (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-max-z i) (f32-bits (if (> nf ff) nf ff))))))
          (when need-z
            (setf (aref *nvn-rec-valid* slot) (logior valid 8)))))))
  nil)

(defun nvn-cmd-set-viewport-swizzles (cb first n swizzles)
  "the swizzles of viewports FIRST.. from N groups of four NVNviewportSwizzles (4 bytes each) at SWIZZLES: their
   values are the 3D engine's (+x 0, -x 1, +y 2 ... -w 7)"
  (declare (type (unsigned-byte 64) cb swizzles) (type (signed-byte 32) first n))
  (when (= (nvn-list-ok first n 3) 1)
    (dotimes (k n)
      (let ((w 0))
        (declare (type (unsigned-byte 32) w))
        (dotimes (c 4)
          (setq w (logior w (ash (logand (nr32 (+ swizzles (* 16 k) (* 4 c))) 7) (* 4 c)))))
        (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-viewport-coordinate-swizzle (wrap 32 (+ first k))) w))))
  nil)

;;; ---- the other dynamic state ----------------------------------------------------------------------------------

(defun nvn-cmd-set-depth-bounds (cb on min-bits max-bits)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) on min-bits max-bits))
  (let ((en (if (/= on 0) 1 0)))
    (declare (type (unsigned-byte 32) en))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-depth-bounds-test) en)
    (when (= en 1)
      (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-depth-bounds-min) min-bits max-bits)))
  nil)

(defun nvn-cmd-set-depth-clamp (cb on)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) on))
  (let* ((en (if (/= on 0) 1 0))
         (slot (nvn-rec-prepare cb))
         (valid (aref *nvn-rec-valid* slot)))
    (declare (type (unsigned-byte 32) en slot valid))
    (unless (and (/= (logand valid #x10) 0) (= (aref *nvn-rec-dclamp* slot) en))
      (when (with-nvn-emit-batch (cb 2)
              (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-clip-control)
                     (if (= en 1)
                         (mxw :3d set-viewport-clip-control (pixel-min-z clamp) (pixel-max-z clamp)
                              (geometry-clip frustum-xy-clip))
                         (mxw :3d set-viewport-clip-control (pixel-min-z clip) (pixel-max-z clip)
                              (geometry-clip frustum-xyz-clip)))))
        (setf (aref *nvn-rec-dclamp* slot) en
              (aref *nvn-rec-valid* slot) (logior valid #x10)))))
  nil)

(defun nvn-cmd-set-sample-mask (cb mask)
  "MASK's 16 low bits in the sample masks of the four pixels of a quad"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) mask))
  (let* ((m (logand mask #xFFFF))
         (slot (nvn-rec-prepare cb))
         (valid (aref *nvn-rec-valid* slot)))
    (declare (type (unsigned-byte 32) m slot valid))
    (unless (and (/= (logand valid #x20) 0) (= (aref *nvn-rec-smask* slot) m))
      (when (with-nvn-emit-batch (cb 5)
              (put-inc +nvn-sub-3d+ (mxr :3d set-sample-mask-x0-y0) 4)
              (put m) (put m) (put m) (put m))
        (setf (aref *nvn-rec-smask* slot) m
              (aref *nvn-rec-valid* slot) (logior valid #x20)))))
  nil)

(defun nvn-cmd-set-patch-size (cb size)
  "the vertices of a patch, 1 to 32: another size is ignored, as ScarletNX does"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) size))
  (when (and (> size 0) (<= size 32))
    (let* ((sz (wrap 32 size))
           (slot (nvn-rec-prepare cb))
           (valid (aref *nvn-rec-valid* slot)))
      (declare (type (unsigned-byte 32) sz slot valid))
      (unless (and (/= (logand valid #x40) 0) (= (aref *nvn-rec-patch* slot) sz))
        (when (with-nvn-emit-batch (cb 1)
                (put-imm +nvn-sub-3d+ (mxr :3d set-patch) sz))
          (setf (aref *nvn-rec-patch* slot) sz
                (aref *nvn-rec-valid* slot) (logior valid #x40))))))
  nil)

(defun nvn-cmd-set-tess-levels (cb levels outer)
  "the 4 outer (OUTER 1) or 2 inner tessellation levels, floats at LEVELS"
  (declare (type (unsigned-byte 64) cb levels) (type (unsigned-byte 32) outer))
  (if (= outer 1)
      (with-nvn-emit-batch (cb 5)
        (put-inc +nvn-sub-3d+ (mxr :3d set-tessellation-lod-u0-or-density) 4)
        (put (nr32 levels))
        (put (nr32 (+ levels 4)))
        (put (nr32 (+ levels 8)))
        (put (nr32 (+ levels 12))))
      (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-tg-lod-interior-u) (nr32 levels) (nr32 (+ levels 4))))
  nil)

(defun nvn-cmd-set-render-enable-conditional (cb mode address)
  "render only when the two values at ADDRESS are equal (MODE 0) or not equal (MODE 1)"
  (declare (type (unsigned-byte 64) cb address) (type (unsigned-byte 32) mode))
  (with-nvn-emit-batch (cb 4)
    (put-inc +nvn-sub-3d+ (mxr :3d set-render-enable-a) 3)
    (put (ldb (byte 8 32) address))
    (put (ldb (byte 32 0) address))
    (put (if (= (logand mode 1) 0)
             (mxv :3d set-render-enable-c mode render-if-equal)
             (mxv :3d set-render-enable-c mode render-if-not-equal))))
  nil)

(defun nvn-cmd-set-subpixel-precision-bias (cb x y)
  "the extra subpixel bits X and Y (0 to 8) of each viewport's snap grid; others are ignored, as ScarletNX does"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) x y))
  (when (and (>= x 0) (<= x 8) (>= y 0) (<= y 8))
    (let ((val (logior (wrap 32 x) (ash (wrap 32 y) 8))))
      (declare (type (unsigned-byte 32) val))
      (with-nvn-emit-batch (cb 32)
        (dotimes (i 16)
          (put-1 +nvn-sub-3d+ (mxr :3d set-viewport-increase-snap-grid-precision i) val)))))
  nil)

(defun nvn-sub-find-fn (map funcs start targets sorted fn)
  "find function ID FN in FUNCS[START..START+TARGETS-1] -> index 0..TARGETS-1, or TARGETS if absent"
  (declare (type (unsigned-byte 64) map) (type (unsigned-byte 32) funcs start targets fn))
  (if sorted
      (let ((lo 0) (hi targets))
        (declare (type (unsigned-byte 32) lo hi))
        (loop while (< lo hi)
              do (let* ((mid (+ lo (ash (- hi lo) -1)))
                        (found (nr32 (+ map funcs (* 4 (+ start mid))))))
                   (declare (type (unsigned-byte 32) mid found))
                   (if (< found fn)
                       (setq lo (+ mid 1))
                       (setq hi mid))))
        (if (and (< lo targets) (= (nr32 (+ map funcs (* 4 (+ start lo)))) fn))
            lo
            targets))
      (let ((k 0))
        (declare (type (unsigned-byte 32) k))
        (loop while (< k targets)
              do (when (= (nr32 (+ map funcs (* 4 (+ start k)))) fn)
                   (return-from nvn-sub-find-fn k))
                 (setq k (+ k 1)))
        targets)))

(defun nvn-cmd-set-program-subroutines (cb prog stage first count values)
  "patch PROG's STAGE compiler constant bank 1 subroutine jump table via Maxwell LOAD_CONSTANT_BUFFER"
  (declare (type (unsigned-byte 64) cb prog values) (type (signed-byte 32) stage first count))
  (when (or (= cb 0) (= prog 0) (< stage 0) (> stage 5) (< first 0) (<= count 0) (> count 16384) (= values 0))
    (return-from nvn-cmd-set-program-subroutines nil))
  (let* ((st (wrap 32 stage))
         (map (nvn-sub-get prog st))
         (cb1 (if (= map 0) 0 (nvn-prg-stage-cb1 prog st))))
    (declare (type (unsigned-byte 32) st) (type (unsigned-byte 64) map cb1))
    (when (or (= map 0) (= cb1 0))
      (return-from nvn-cmd-set-program-subroutines nil))
    (let* ((major (nr32 (+ map 8)))
           (minor (nr32 (+ map 12)))
           (sorted (or (> major 1) (and (= major 1) (>= minor 9))))
           (absolute (nr32 (+ map 28)))
           (table (nr32 (+ map 36)))
           (code (nr32 (+ map 48)))
           (calls (nr32 (+ map 56)))
           (call-off (nr32 (+ map 60)))
           (funcs (nr32 (+ map 64)))
           (targs (nr32 (+ map 68)))
           (shader-addr (nr64 (+ prog +prg-stage-base+ (* 8 st))))
           (base (if (/= absolute 0)
                     (wrap 32 (+ (ldb (byte 32 0) shader-addr) (if (= st +nvn-stage-compute+) 0 80)))
                     0))
           (ufirst (wrap 32 first))
           (ucount (wrap 32 count)))
      (declare (type (unsigned-byte 32) major minor absolute table code calls call-off funcs targs base ufirst ucount)
               (type (unsigned-byte 64) shader-addr))
      ;; Pass 1: validate every matched uniform value before emitting any GPU writes (matches ScarletNX)
      (dotimes (i calls)
        (let* ((rec (+ map call-off (* 16 i)))
               (targets (nr32 rec))
               (arr (nr32 (+ rec 4)))
               (start (nr32 (+ rec 8)))
               (uniform (nr32 (+ rec 12))))
          (declare (type (unsigned-byte 64) rec) (type (unsigned-byte 32) targets arr start uniform))
          (dotimes (j arr)
            (let ((loc (wrap 32 (+ uniform j))))
              (declare (type (unsigned-byte 32) loc))
              (when (and (>= loc ufirst) (< (- loc ufirst) ucount))
                (let* ((fn (nr32 (+ values (* 4 (- loc ufirst)))))
                       (k (nvn-sub-find-fn map funcs start targets sorted fn)))
                  (declare (type (unsigned-byte 32) fn k))
                  (when (= k targets)
                    (return-from nvn-cmd-set-program-subroutines nil))))))))
      ;; Pass 2: emit Maxwell 3D constant buffer writes into compiler constant bank 1
      (let ((sel-done nil)
            (entry 0))
        (declare (type (unsigned-byte 32) entry))
        (dotimes (i calls)
          (let* ((rec (+ map call-off (* 16 i)))
                 (targets (nr32 rec))
                 (arr (nr32 (+ rec 4)))
                 (start (nr32 (+ rec 8)))
                 (uniform (nr32 (+ rec 12))))
            (declare (type (unsigned-byte 64) rec) (type (unsigned-byte 32) targets arr start uniform))
            (dotimes (j arr)
              (let ((loc (wrap 32 (+ uniform j))))
                (declare (type (unsigned-byte 32) loc))
                (when (and (>= loc ufirst) (< (- loc ufirst) ucount))
                  (let* ((fn (nr32 (+ values (* 4 (- loc ufirst)))))
                         (k (nvn-sub-find-fn map funcs start targets sorted fn))
                         (lbl (nr32 (+ map targs (* 4 (+ start k)))))
                         (off (nr32 (+ map code (* 4 lbl))))
                         (val (wrap 32 (+ base off))))
                    (declare (type (unsigned-byte 32) fn k lbl off val))
                    (unless sel-done
                      (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 3)
                      (nvn-emit-word cb #x10000)
                      (nvn-emit-word cb (ldb (byte 8 32) cb1))
                      (nvn-emit-word cb (ldb (byte 32 0) cb1))
                      (setq sel-done t))
                    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d load-constant-buffer-offset) (* 4 (+ table entry)))
                    (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) val))))
              (setq entry (+ entry 1))))))))
  nil)

(defun nvn-f32-u8 (bits)
  "quantize IEEE f32 BITS clamped to [0, 1] into an 8-bit unsigned integer 0..255"
  (declare (type (unsigned-byte 32) bits))
  (let ((v (bits-f32 bits)))
    (declare (type single-float v))
    (cond ((or (not (= v v)) (<= v 0.0)) 0)
          ((>= v 1.0) 255)
          (t (min 255 (max 0 (truncate (+ (* v 255.0) 0.5))))))))

(defun nvn-cmd-bind-coverage-modulation-table (cb entries)
  "bind 16 float coverage modulation weights into Maxwell/Ampere TIR coefficient table (or linear when ENTRIES=0)"
  (declare (type (unsigned-byte 64) cb entries))
  (if (= entries 0)
      (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-tir-modulation-function)
                    (mxv :3d set-tir-modulation-function select linear))
      (progn
        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-tir-modulation-coefficient-table 0) 4)
        (dotimes (w 4)
          (let* ((base (+ entries (* 16 w)))
                 (b0 (nvn-f32-u8 (nr32 base)))
                 (b1 (nvn-f32-u8 (nr32 (+ base 4))))
                 (b2 (nvn-f32-u8 (nr32 (+ base 8))))
                 (b3 (nvn-f32-u8 (nr32 (+ base 12)))))
            (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) b0 b1 b2 b3))
            (nvn-emit-word cb (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))))
        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-tir-modulation-function)
                      (mxv :3d set-tir-modulation-function select table))))
  nil)

(defun nvn-cmd-set-conservative-raster-dilate (cb dilate)
  "set conservative rasterization dilation on GA10F (SET_CONSERVATIVE_RASTER_CONTROL); GM20B has no method"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) dilate))
  (mx-model-case
   (:ga10f
    (let* ((v (bits-f32 dilate))
           (bloat (cond ((or (not (= v v)) (<= v 0.0)) 0)
                        ((<= v 0.25) 1)
                        ((<= v 0.50) 2)
                        (t 3))))
      (declare (type single-float v) (type (unsigned-byte 32) bloat))
      (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-conservative-raster-control) bloat)))
   (t (nvn-cmd-no-method 48 0)))
  nil)

(defun nvn-cmd-bind-shading-rate-image (cb tex view)
  "bind (or unbind when TEX=0) a variable-rate shading index surface on GA10F; GM20B has no method"
  (declare (type (unsigned-byte 64) cb tex view))
  (mx-model-case
   (:ga10f
    (if (= tex 0)
        (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-variable-pixel-rate-shading-control 0) 0)
        (let* ((vs (if (= view 0) 0 (nr8 view)))
               (gva (nr64 (+ tex +tex-gpu+)))
               (w (max 1 (nr32 (+ tex +tex-width+))))
               (h (max 1 (nr32 (+ tex +tex-height+))))
               (d (max 1 (nr32 (+ tex +tex-depth+))))
               (base-layer (if (logbitp 1 vs) (nr16 (+ view 6)) 0))
               (bits (nr8 (+ tex +tex-bits+)))
               (lbh (nvn-tex-bh bits h)))
          (declare (type (unsigned-byte 8) vs) (type (unsigned-byte 64) gva)
                   (type (unsigned-byte 32) w h d base-layer bits lbh))
          (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-shading-rate-index-surface-address-a 0) 8)
          (nvn-emit-word cb (ldb (byte 8 32) gva))
          (nvn-emit-word cb (ldb (byte 32 0) gva))
          (nvn-emit-word cb (logior (logand w #xFFF) (ash (logand h #xFFF) 16)))
          (nvn-emit-word cb (logand d #xFFF))
          (nvn-emit-word cb (logand base-layer #xFFF))
          (nvn-emit-word cb 0)
          (nvn-emit-word cb (ash (logand lbh #xF) 4))
          (nvn-emit-word cb (logand w #xFFF))
          (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-variable-pixel-rate-shading-control 0) 1))))
   (t (nvn-cmd-no-method 50 2)))
  nil)

(defun nvn-cmd-shading-rate-image-palette (cb vp n rates)
  "program GA10F variable-rate shading palette (up to 16 4-bit entries) for viewport VP; GM20B has no method"
  (declare (type (unsigned-byte 64) cb rates) (type (signed-byte 32) vp n))
  (mx-model-case
   (:ga10f
    (when (and (>= vp 0) (< vp 16) (> n 0) (/= rates 0))
      (let ((cnt (min (wrap 32 n) 16))
            (lo 0)
            (hi 0))
        (declare (type (unsigned-byte 32) cnt lo hi))
        (dotimes (i cnt)
          (let ((r (logand (nr32 (+ rates (* 4 i))) #xF)))
            (declare (type (unsigned-byte 32) r))
            (if (< i 8)
                (setq lo (logior lo (ash r (* 4 i))))
                (setq hi (logior hi (ash r (* 4 (- i 8))))))))
        (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-variable-pixel-rate-shading-index-to-rate-a (wrap 32 vp)) lo hi))))
   (t (nvn-cmd-no-method 51 3)))
  nil)

(defun nvn-cmd-set-shading-rate-palette-mode (cb mode)
  "select GA10F VRS palette index source; GM20B has no method"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) mode))
  (mx-model-case
   (:ga10f
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-variable-pixel-rate-shading-table-select) (logand (wrap 32 mode) 3)))
   (t (nvn-cmd-no-method 52 4)))
  nil)

(defun nvn-cmd-no-method (bit what)
  "say once that GM20B's class has no method for WHAT"
  (declare (type (unsigned-byte 8) bit) (type (unsigned-byte 32) what))
  (strongly (machine)
    (when (nvn-refuse bit)
      (say-on 0 "nvn: ")
      (case what
        (0 (say-on 0 "SetConservativeRasterDilate"))
        (1 (say-on 0 "BindCoverageModulationTable"))
        (2 (say-on 0 "BindShadingRateImage"))
        (3 (say-on 0 "ShadingRateImagePalette"))
        (otherwise (say-on 0 "SetShadingRatePaletteMode")))
      (say 0 " has no method in GM20B's class: no effect")))
  nil)

(defun nvn-cmd-set-zcull-zf32-compression-enable (cb on)
  "toggle Maxwell/Ampere Z compression and ZCull ZF32 format"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) on))
  (when (/= cb 0)
    (let ((en (if (/= on 0) 1 0)))
      (declare (type (unsigned-byte 32) en))
      (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-z-compression) en)
      (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-zcull-dir-format) (ash (if (/= en 0) 3 1) 16))))
  nil)

(defun nvn-cmd-override-subtile-size (cb on size)
  "program Maxwell/Ampere subtiling performance knobs A/B when ON /= 0 (reset to 0 when ON = 0)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) on) (type (signed-byte 32) size))
  (when (/= cb 0)
    (let* ((k (if (and (/= on 0) (> size 0)) (min (wrap 32 size) 255) 0))
           (ka (logior k (ash k 8) (ash k 16) (ash k 24))))
      (declare (type (unsigned-byte 32) k ka))
      (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d set-subtiling-perf-knob-a) ka k)))
  nil)

(defun nvn-cmd-set-shader-scratch-memory (cb pool off sz)
  "program Maxwell/Ampere 3D and compute shader local (scratch) memory base and size"
  (declare (type (unsigned-byte 64) cb pool sz) (type (signed-byte 64) off))
  (when (/= cb 0)
    (let* ((base (if (and (/= pool 0) (> sz 0))
                     (wrap 64 (+ (the (signed-byte 64) (nvn-memory-pool-get-buffer-address pool)) off))
                     0))
           (bytes (if (and (/= base 0) (> sz 0)) sz 0)))
      (declare (type (unsigned-byte 64) base bytes))
      (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-shader-local-memory-a) 4)
      (nvn-emit-word cb (ldb (byte 8 32) base))
      (nvn-emit-word cb (ldb (byte 32 0) base))
      (nvn-emit-word cb (ldb (byte 6 32) bytes))
      (nvn-emit-word cb (ldb (byte 32 0) bytes))
      (nvn-emit-inc cb +nvn-sub-compute+ (mxr :compute set-shader-local-memory-a) 2)
      (nvn-emit-word cb (ldb (byte 8 32) base))
      (nvn-emit-word cb (ldb (byte 32 0) base))
      (nvn-emit-inc cb +nvn-sub-compute+ (mxr :compute set-shader-local-memory-non-throttled-a) 2)
      (nvn-emit-word cb (ldb (byte 8 32) bytes))
      (nvn-emit-word cb (ldb (byte 32 0) bytes))))
  nil)

(defun nvn-cmd-set-stencil-cull-criteria (cb fn ref mask)
  "program Maxwell/Ampere ZCull stencil criterion (NVN compare func 1..8 -> sfunc 0..7)"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) fn ref mask))
  (when (/= cb 0)
    (let ((sfunc (if (and (>= fn 1) (<= fn 8)) (wrap 32 (- fn 1)) 7)))
      (declare (type (unsigned-byte 32) sfunc))
      (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-zcull-criterion)
                  (logior sfunc
                          (ash (logand (wrap 32 ref) #xFF) 16)
                          (ash (logand (wrap 32 mask) #xFF) 24)))))
  nil)

(defun nvn-cmd-set-zcull-storage (cb addr sz)
  "program Maxwell/Ampere ZCull save/restore storage range [ADDR, ADDR+SZ-1]"
  (declare (type (unsigned-byte 64) cb addr sz))
  (when (and (/= cb 0) (/= addr 0) (> sz 0))
    (let ((limit (+ addr sz -1)))
      (declare (type (unsigned-byte 64) limit))
      (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-zcull-storage-a) 4)
      (nvn-emit-word cb (ldb (byte 8 32) addr))
      (nvn-emit-word cb (ldb (byte 32 0) addr))
      (nvn-emit-word cb (ldb (byte 8 32) limit))
      (nvn-emit-word cb (ldb (byte 32 0) limit))))
  nil)

(defun nvn-cmd-set-tiled-cache-action (cb action)
  "emit Maxwell/Ampere TILED_CACHE_BARRIER on NVN_TILED_CACHE_ACTION_FLUSH (2) or FLUSH_NO_TILING (3)"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) action))
  (when (and (/= cb 0) (or (= action 2) (= action 3)))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d tiled-cache-barrier) 0))
  nil)

(defun nvn-cmd-set-geometry-processing-mode (cb mode)
  "program Maxwell/Ampere viewport multicast ordering (0=viewport-order, 1=primitive-order)"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) mode))
  (when (/= cb 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-viewport-multicast) (logand (wrap 32 mode) 1)))
  nil)

(defun nvn-cmd-set-tiled-cache-tile-size (cb w h)
  "program Maxwell/Ampere pixel-shader interlock tile coalescer size (8x8 when W,H <= 8, else 16x16)"
  (declare (type (unsigned-byte 64) cb) (type (signed-byte 32) w h))
  (when (/= cb 0)
    (let ((small (and (> w 0) (<= w 8) (> h 0) (<= h 8))))
      (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-pixel-shader-interlock-control) (if small 4 0))))
  nil)

;;; ---- the command buffer's own fields ---------------------------------------------------------------------------

(defun nvn-cmd-set-callback-on (cb bit on)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) bit on))
  (let ((w (nr32 (+ cb +cb-callback-on+))))
    (declare (type (unsigned-byte 32) w))
    (nw32 (+ cb +cb-callback-on+) (if (/= on 0) (logior w (ash 1 bit)) (logand w (lognot (ash 1 bit))))))
  nil)

;;; ---- the hooks ------------------------------------------------------------------------------------------------

(defhook nvn-command-buffer-set-viewports "nvnCommandBufferSetViewports"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (v :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-const-float*) :weak t
  (nvn-cmd-set-viewports cb first n v))
(defhook nvn-command-buffer-set-scissors "nvnCommandBufferSetScissors"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (rects :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-const-int*) :weak t
  (nvn-cmd-set-scissors cb first n rects))
(defhook nvn-command-buffer-set-depth-ranges "nvnCommandBufferSetDepthRanges"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (ranges :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-const-float*) :weak t
  (nvn-cmd-set-depth-ranges cb first n ranges))
(defhook nvn-command-buffer-set-viewport-swizzles "nvnCommandBufferSetViewportSwizzles"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (sw :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-const-nvnviewportswizzle*) :weak t
  (nvn-cmd-set-viewport-swizzles cb first n sw))
(defhook nvn-command-buffer-set-depth-bounds "nvnCommandBufferSetDepthBounds"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool) (lo :f32) (hi :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnboolean nvn-float nvn-float) :weak t
  (nvn-cmd-set-depth-bounds cb on lo hi))
(defhook nvn-command-buffer-set-depth-clamp "nvnCommandBufferSetDepthClamp"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnboolean) :weak t
  (nvn-cmd-set-depth-clamp cb on))
(defhook nvn-command-buffer-set-sample-mask "nvnCommandBufferSetSampleMask"
  :family command-buffer :ret :void :args ((cb :addr) (mask :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int) :weak t
  (nvn-cmd-set-sample-mask cb (wrap 32 mask)))
(defhook nvn-command-buffer-set-provoking-vertex-mode "nvnCommandBufferSetProvokingVertexMode"
  :family command-buffer :ret :void :args ((cb :addr) (mode :i32)) :weak t
  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-provoking-vertex) (logand (wrap 32 mode) 1)))
(defhook nvn-command-buffer-set-patch-size "nvnCommandBufferSetPatchSize"
  :family command-buffer :ret :void :args ((cb :addr) (size :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int) :weak t
  (nvn-cmd-set-patch-size cb size))
(defhook nvn-command-buffer-set-inner-tessellation-levels "nvnCommandBufferSetInnerTessellationLevels"
  :family command-buffer :ret :void :args ((cb :addr) (levels :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-float*)
  (nvn-cmd-set-tess-levels cb levels 0))
(defhook nvn-command-buffer-set-outer-tessellation-levels "nvnCommandBufferSetOuterTessellationLevels"
  :family command-buffer :ret :void :args ((cb :addr) (levels :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-float*)
  (nvn-cmd-set-tess-levels cb levels 1))
(defhook nvn-command-buffer-set-render-enable "nvnCommandBufferSetRenderEnable"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnboolean) :weak t
  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-render-enable-c)
                (if (/= on 0) (mxv :3d set-render-enable-c mode true) (mxv :3d set-render-enable-c mode false))))
(defhook nvn-command-buffer-set-render-enable-conditional "nvnCommandBufferSetRenderEnableConditional"
  :family command-buffer :ret :void :args ((cb :addr) (mode :i32) (addr :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnconditionalrendermode nvn-nvnbufferaddress) :weak t
  (nvn-cmd-set-render-enable-conditional cb (wrap 32 mode) addr))
(defhook nvn-command-buffer-set-conservative-raster-enable "nvnCommandBufferSetConservativeRasterEnable"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnboolean) :weak t
  (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-conservative-raster) (if (/= on 0) 1 0)))
(defhook nvn-command-buffer-set-conservative-raster-dilate "nvnCommandBufferSetConservativeRasterDilate"
  :family command-buffer :ret :void :args ((cb :addr) (dilate :f32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-float) :weak t
  (nvn-cmd-set-conservative-raster-dilate cb dilate))
(defhook nvn-command-buffer-set-subpixel-precision-bias "nvnCommandBufferSetSubpixelPrecisionBias"
  :family command-buffer :ret :void :args ((cb :addr) (x :i32) (y :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int) :weak t
  (nvn-cmd-set-subpixel-precision-bias cb x y))
(defhook nvn-command-buffer-bind-coverage-modulation-table "nvnCommandBufferBindCoverageModulationTable"
  :family command-buffer :ret :void :args ((cb :addr) (entries :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-float*)
  (nvn-cmd-bind-coverage-modulation-table cb entries))
(defhook nvn-command-buffer-bind-shading-rate-image "nvnCommandBufferBindShadingRateImage"
  :family command-buffer :ret :void :args ((cb :addr) (tex :addr) (view :addr))
  (nvn-cmd-bind-shading-rate-image cb tex view))
(defhook nvn-command-buffer-shading-rate-image-palette "nvnCommandBufferShadingRateImagePalette"
  :family command-buffer :ret :void :args ((cb :addr) (vp :i32) (n :i32) (rates :addr))
  (nvn-cmd-shading-rate-image-palette cb vp n rates))
(defhook nvn-command-buffer-set-shading-rate-palette-mode "nvnCommandBufferSetShadingRatePaletteMode"
  :family command-buffer :ret :void :args ((cb :addr) (mode :i32))
  (nvn-cmd-set-shading-rate-palette-mode cb mode))
(defhook nvn-command-buffer-set-program-subroutines "nvnCommandBufferSetProgramSubroutines"
  :family command-buffer :ret :void :args ((cb :addr) (prog :addr) (stage :i32) (first :i32) (n :i32) (values :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnprogram* nvn-nvnshaderstage nvn-const-int nvn-const-int nvn-const-int*)
  (nvn-cmd-set-program-subroutines cb prog stage first n values))
(defhook nvn-command-buffer-set-geometry-processing-mode "nvnCommandBufferSetGeometryProcessingMode"
  :family command-buffer :ret :void :args ((cb :addr) (mode :i32))
  (nvn-cmd-set-geometry-processing-mode cb mode))

;; the hints with nothing to write, as ScarletNX records nothing for them
(defhook nvn-command-buffer-set-color-reduction-enable "nvnCommandBufferSetColorReductionEnable"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool))
  (when (/= cb 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-blend-opt-control) (if (/= on 0) 1 0)))
  0)
(defhook nvn-command-buffer-set-color-reduction-thresholds "nvnCommandBufferSetColorReductionThresholds"
  :family command-buffer :ret :void :args ((cb :addr) (fc :i32) (cons :i32) (aggr :i32))
  (when (/= cb 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d set-compression-threshold) (logand (wrap 32 cons) #xF)))
  0)
(defhook nvn-command-buffer-set-zcull-zf32-compression-enable "nvnCommandBufferSetZCullZF32CompressionEnable"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool))
  (nvn-cmd-set-zcull-zf32-compression-enable cb on))
(defhook nvn-command-buffer-override-subtile-size "nvnCommandBufferOverrideSubtileSize"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool) (size :i32))
  (nvn-cmd-override-subtile-size cb on size))
(defhook nvn-command-buffer-resolve-depth-buffer "nvnCommandBufferResolveDepthBuffer"
  :family command-buffer :ret :void :args ((cb :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer*)
  (when (/= cb 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d decompress-zeta-surface) #x11))
  0)
(defhook nvn-command-buffer-set-stencil-cull-criteria "nvnCommandBufferSetStencilCullCriteria"
  :family command-buffer :ret :void :args ((cb :addr) (fn :i32) (ref :i32) (mask :i32))
  (nvn-cmd-set-stencil-cull-criteria cb fn ref mask))
(defhook nvn-command-buffer-save-zcull-data "nvnCommandBufferSaveZCullData"
  :family command-buffer :ret :void :args ((cb :addr) (addr :u64) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress nvn-size_t)
  (nvn-cmd-set-zcull-storage cb addr sz))
(defhook nvn-command-buffer-restore-zcull-data "nvnCommandBufferRestoreZCullData"
  :family command-buffer :ret :void :args ((cb :addr) (addr :u64) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnbufferaddress nvn-size_t)
  (nvn-cmd-set-zcull-storage cb addr sz))
(defhook nvn-command-buffer-set-shader-scratch-memory "nvnCommandBufferSetShaderScratchMemory"
  :family command-buffer :ret :void :args ((cb :addr) (pool :addr) (off :isize) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-const-nvnmemorypool* nvn-ptrdiff_t nvn-size_t)
  (nvn-cmd-set-shader-scratch-memory cb pool off sz))
(defhook nvn-command-buffer-set-compute-workload-priority "nvnCommandBufferSetComputeWorkloadPriority"
  :family command-buffer :ret :void :args ((cb :addr) (priority :i32))
  (when (/= cb 0)
    (nvn-emit-imm cb +nvn-sub-compute+ (mxr :compute activate-perf-settings-for-compute-context)
                  (if (/= priority 0) 1 0)))
  0)
(defhook nvn-command-buffer-set-tiled-cache-action "nvnCommandBufferSetTiledCacheAction"
  :family command-buffer :ret :void :args ((cb :addr) (action :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvntiledcacheaction)
  (nvn-cmd-set-tiled-cache-action cb action))
(defhook nvn-command-buffer-set-tiled-cache-tile-size "nvnCommandBufferSetTiledCacheTileSize"
  :family command-buffer :ret :void :args ((cb :addr) (w :i32) (h :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int)
  (nvn-cmd-set-tiled-cache-tile-size cb w h))
(defhook nvn-command-buffer-set-recording-mode "nvnCommandBufferSetRecordingMode"
  :family command-buffer :ret :void :args ((cb :addr) (mode :i32))
  0)
(defhook nvn-command-buffer-set-compute-overlap-mode "nvnCommandBufferSetComputeOverlapMode"
  :family command-buffer :ret :void :args ((cb :addr) (mode :i32))
  0)
(defhook nvn-command-buffer-discard-color "nvnCommandBufferDiscardColor"
  :family command-buffer :ret :void :args ((cb :addr) (index :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int)
  (when (and (/= cb 0) (>= index 0) (< index 8))
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d decompress-surface) (wrap 32 index)))
  0)
(defhook nvn-command-buffer-discard-depth-stencil "nvnCommandBufferDiscardDepthStencil"
  :family command-buffer :ret :void :args ((cb :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer*)
  (when (/= cb 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d clear-zcull-region) #x11))
  0)

;; the command buffer's own fields
(defhook nvn-command-buffer-is-recording "nvnCommandBufferIsRecording"
  :family command-buffer :ret :bool :args ((cb :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvncommandbuffer*) :weak t
  (if (= (nr32 (+ cb +cb-recording+)) 0) 0 1))
(defhook nvn-command-buffer-set-copy-row-stride "nvnCommandBufferSetCopyRowStride"
  :family command-buffer :ret :void :args ((cb :addr) (stride :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-ptrdiff_t) :weak t
  (nw32 (+ cb +cb-row-stride+) (wrap 32 stride)))
(defhook nvn-command-buffer-set-copy-image-stride "nvnCommandBufferSetCopyImageStride"
  :family command-buffer :ret :void :args ((cb :addr) (stride :isize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-ptrdiff_t) :weak t
  (nw32 (+ cb +cb-image-stride+) (wrap 32 stride)))
(defhook nvn-command-buffer-get-copy-row-stride "nvnCommandBufferGetCopyRowStride"
  :family command-buffer :ret :isize :args ((cb :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvncommandbuffer*)
  (sext 32 (nr32 (+ cb +cb-row-stride+))))
(defhook nvn-command-buffer-get-copy-image-stride "nvnCommandBufferGetCopyImageStride"
  :family command-buffer :ret :isize :args ((cb :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvncommandbuffer*)
  (sext 32 (nr32 (+ cb +cb-image-stride+))))
(defhook nvn-command-buffer-set-memory-callback "nvnCommandBufferSetMemoryCallback"
  :family command-buffer :ret :void :args ((cb :addr) (fn :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-pfnnvncommandbuffermemorycallbackproc)
  (nw64 (+ cb +cb-callback+) fn))
(defhook nvn-command-buffer-set-memory-callback-data "nvnCommandBufferSetMemoryCallbackData"
  :family command-buffer :ret :void :args ((cb :addr) (data :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-void*)
  (nw64 (+ cb +cb-callback-data+) data))
(defhook nvn-command-buffer-get-memory-callback "nvnCommandBufferGetMemoryCallback"
  :family command-buffer :ret :addr :args ((cb :addr)) :nvn-ret nvn-pfnnvncommandbuffermemorycallbackproc :nvn-args (nvn-const-nvncommandbuffer*)
  (nr64 (+ cb +cb-callback+)))
(defhook nvn-command-buffer-get-memory-callback-data "nvnCommandBufferGetMemoryCallbackData"
  :family command-buffer :ret :addr :args ((cb :addr)) :nvn-ret nvn-void* :nvn-args (nvn-const-nvncommandbuffer*)
  (nr64 (+ cb +cb-callback-data+)))
(defhook nvn-command-buffer-set-command-memory-callback-enabled "nvnCommandBufferSetCommandMemoryCallbackEnabled"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool))
  (nvn-cmd-set-callback-on cb 0 on))
(defhook nvn-command-buffer-set-control-memory-callback-enabled "nvnCommandBufferSetControlMemoryCallbackEnabled"
  :family command-buffer :ret :void :args ((cb :addr) (on :bool))
  (nvn-cmd-set-callback-on cb 1 on))
