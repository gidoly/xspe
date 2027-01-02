;;;; guilist.lisp - declarative 2D display list and RGBA8 glyph atlas for GPU-accelerated GUI rendering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Records every UI primitive (solid fills/triangles/lines, analytic SDF rounded cards/boxes/frames/
;;;; discs/rings, RGBA8 glyph-atlas quads, and rounded/feathered cover and banner quads) into a flat,
;;;; zero-allocation static vertex and batch buffer when *DL-ACTIVE* is 1. When *DL-ACTIVE* is 0
;;;; (headless unit tests and CPU software fallback), canvas.lisp/letters.lisp/art.lisp/ground.lisp
;;;; keep their direct CPU pixel paths unchanged.
(in-package :gui.xmb)

(declaim (type u32 *cv-at* *cv-w* *cv-h*) (type s32 *clip-x0* *clip-y0* *clip-x1* *clip-y1*))
(defparameter *cv-at* 0)                ; its first dot in guest memory
(defparameter *cv-w* 0)
(defparameter *cv-h* 0)
(defparameter *clip-x0* 0)              ; the clip: these columns and rows, the ends not in it
(defparameter *clip-y0* 0)
(defparameter *clip-x1* 0)
(defparameter *clip-y1* 0)

(defconstant +dl-prog-solid+ 0 "vertex-coloured triangles")
(defconstant +dl-prog-sdf+   1 "analytic rounded box, bordered card, frame, disc, and open/closed ring")
(defconstant +dl-prog-tex+   2 "RGBA8 textured quad with tint, optional rounded clip, and horizontal feather")

(defconstant +dl-blend-alpha+ 0 "standard SRC_ALPHA / ONE_MINUS_SRC_ALPHA blend")
(defconstant +dl-blend-add+   1 "additive SRC_ALPHA / ONE blend (animated wave ribbons)")
(defconstant +dl-blend-none+  2 "opaque overwrite (blend disabled)")

(defconstant +dl-vfloats+     20 "5 vec4s per vertex: clip pos, v0, v1, v2, v3")
(defconstant +dl-max-verts+   3072 "1024 triangles per flush (fits inside LV2 swraster 4096-vert pool)")
(defconstant +dl-max-batches+ 256 "maximum coalesced draw batches per flush")
(defconstant +dl-vert-floats+ (* +dl-max-verts+ +dl-vfloats+))

(declaim (type u8 *dl-active* *dl-has-clear* *dl-failed*)
         (type u32 *dl-clear-col* *dl-vcount* *dl-bcount* *dl-total-verts* *dl-total-batches* *dl-flushes*)
         (type single-float *dl-inv-w* *dl-inv-h*)
         (type (simple-array single-float (#.+dl-vert-floats+)) *dl-verts*)
         (type (simple-array u8 (#.+dl-max-batches+)) *dl-b-prog* *dl-b-blend* *dl-b-filter*)
         (type (simple-array u32 (#.+dl-max-batches+))
               *dl-b-vfirst* *dl-b-vcount* *dl-b-scx* *dl-b-scy* *dl-b-scw* *dl-b-sch*
               *dl-b-tex-addr* *dl-b-tex-w* *dl-b-tex-h* *dl-b-tex-gen*))

(defparameter *dl-active* 0)
(defparameter *dl-has-clear* 0)
(defparameter *dl-failed* 0)
(defparameter *dl-clear-col* #xFF000000)
(defparameter *dl-vcount* 0)
(defparameter *dl-bcount* 0)
(defparameter *dl-total-verts* 0)
(defparameter *dl-total-batches* 0)
(defparameter *dl-flushes* 0)
(defparameter *dl-inv-w* (/ 2.0 1280.0))
(defparameter *dl-inv-h* (/ 2.0 720.0))

(defvar *dl-verts* (make-array +dl-vert-floats+ :element-type 'single-float :initial-element 0.0))
(defvar *dl-b-prog* (make-array +dl-max-batches+ :element-type 'u8 :initial-element 0))
(defvar *dl-b-blend* (make-array +dl-max-batches+ :element-type 'u8 :initial-element 0))
(defvar *dl-b-filter* (make-array +dl-max-batches+ :element-type 'u8 :initial-element 0))
(defvar *dl-b-vfirst* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-vcount* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-scx* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-scy* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-scw* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-sch* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-tex-addr* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-tex-w* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-tex-h* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))
(defvar *dl-b-tex-gen* (make-array +dl-max-batches+ :element-type 'u32 :initial-element 0))

;;; Mid-frame flush hook overridden by guigfx.lisp when a GPU presenter is loaded.
(declaim (notinline dl-flush-hook))
(defun dl-flush-hook ()
  "Flush buffered display-list batches to the active GPU presenter mid-frame -> 1 ok, 0 fail."
  1)

(defun dl-begin ()
  "Begin recording a GPU display list for the active canvas size (*CV-W* x *CV-H*)."
  (let ((w (max 1 *cv-w*)) (h (max 1 *cv-h*)))
    (declare (type u32 w h))
    (setq *dl-active* 1
          *dl-has-clear* 0
          *dl-failed* 0
          *dl-clear-col* #xFF000000
          *dl-vcount* 0
          *dl-bcount* 0
          *dl-total-verts* 0
          *dl-total-batches* 0
          *dl-flushes* 0
          *dl-inv-w* (/ 2.0 (float w 1.0))
          *dl-inv-h* (/ 2.0 (float h 1.0))))
  nil)

(defun dl-end ()
  "Stop recording into the display list."
  (setq *dl-active* 0)
  nil)

(defun dl-flush-mid ()
  "Flush current display-list batches mid-frame when buffers fill."
  (when (> *dl-bcount* 0)
    (setq *dl-flushes* (wrap 32 (+ *dl-flushes* 1)))
    (when (= (dl-flush-hook) 0)
      (setq *dl-failed* 1))
    (setq *dl-vcount* 0 *dl-bcount* 0 *dl-has-clear* 0))
  nil)

(defun dl-reserve (prog blend tex-addr tex-w tex-h tex-gen tex-filter nverts)
  "Reserve NVERTS in a matching or new display-list batch under the active clip -> first vertex index or #xFFFFFFFF."
  (declare (type u8 prog blend tex-filter) (type u32 tex-addr tex-w tex-h tex-gen nverts))
  (let ((scx (max 0 *clip-x0*))
        (scy (max 0 *clip-y0*))
        (scx1 (max 0 *clip-x1*))
        (scy1 (max 0 *clip-y1*)))
    (declare (type s32 scx scy scx1 scy1))
    (when (or (<= scx1 scx) (<= scy1 scy) (= *dl-failed* 1))
      (return-from dl-reserve #xFFFFFFFF))
    (let ((ux (wrap 32 scx)) (uy (wrap 32 scy))
          (uw (wrap 32 (- scx1 scx))) (uh (wrap 32 (- scy1 scy))))
      (declare (type u32 ux uy uw uh))
      (when (> (+ *dl-vcount* nverts) +dl-max-verts+)
        (dl-flush-mid)
        (when (= *dl-failed* 1) (return-from dl-reserve #xFFFFFFFF)))
      (let ((can-merge 0))
        (declare (type u8 can-merge))
        (when (> *dl-bcount* 0)
          (let ((last (- *dl-bcount* 1)))
            (declare (type u32 last))
            (when (and (= (aref *dl-b-prog* last) prog)
                       (= (aref *dl-b-blend* last) blend)
                       (= (aref *dl-b-scx* last) ux)
                       (= (aref *dl-b-scy* last) uy)
                       (= (aref *dl-b-scw* last) uw)
                       (= (aref *dl-b-sch* last) uh)
                       (or (/= prog +dl-prog-tex+)
                           (and (= (aref *dl-b-tex-addr* last) tex-addr)
                                (= (aref *dl-b-tex-w* last) tex-w)
                                (= (aref *dl-b-tex-h* last) tex-h)
                                (= (aref *dl-b-filter* last) tex-filter)
                                (or (= (aref *dl-b-tex-gen* last) tex-gen)
                                    (and (/= *atlas-at* 0) (= tex-addr *atlas-at*))))))
              (setq can-merge 1)
              (when (and (= prog +dl-prog-tex+) (/= *atlas-at* 0) (= tex-addr *atlas-at*))
                (setf (aref *dl-b-tex-gen* last) tex-gen)))))
        (when (= can-merge 0)
          (when (>= *dl-bcount* +dl-max-batches+)
            (dl-flush-mid)
            (when (= *dl-failed* 1) (return-from dl-reserve #xFFFFFFFF)))
          (let ((b *dl-bcount*))
            (declare (type u32 b))
            (setf (aref *dl-b-prog* b) prog
                  (aref *dl-b-blend* b) blend
                  (aref *dl-b-filter* b) tex-filter
                  (aref *dl-b-vfirst* b) *dl-vcount*
                  (aref *dl-b-vcount* b) 0
                  (aref *dl-b-scx* b) ux
                  (aref *dl-b-scy* b) uy
                  (aref *dl-b-scw* b) uw
                  (aref *dl-b-sch* b) uh
                  (aref *dl-b-tex-addr* b) tex-addr
                  (aref *dl-b-tex-w* b) tex-w
                  (aref *dl-b-tex-h* b) tex-h
                  (aref *dl-b-tex-gen* b) tex-gen)
            (setq *dl-bcount* (+ b 1)
                  *dl-total-batches* (wrap 32 (+ *dl-total-batches* 1)))))
        (let ((v0 *dl-vcount*)
              (b (- *dl-bcount* 1)))
          (declare (type u32 v0 b))
          (setf (aref *dl-b-vcount* b) (+ (aref *dl-b-vcount* b) nverts)
                *dl-vcount* (+ v0 nverts)
                *dl-total-verts* (wrap 32 (+ *dl-total-verts* nverts)))
          v0)))))

(defun dl-put-vert (idx sx sy
                    v0x v0y v0z v0w
                    v1x v1y v1z v1w
                    v2x v2y v2z v2w
                    v3x v3y v3z v3w)
  "Write one display-list vertex at IDX from screen coordinates (SX, SY) and 4 vec4 attributes."
  (declare (type u32 idx)
           (type single-float sx sy v0x v0y v0z v0w v1x v1y v1z v1w v2x v2y v2z v2w v3x v3y v3z v3w))
  (let ((at (* idx +dl-vfloats+))
        (b *dl-verts*))
    (declare (type u32 at))
    (setf (aref b at)        (- (* sx *dl-inv-w*) 1.0)
          (aref b (+ at 1))  (- (* sy *dl-inv-h*) 1.0)
          (aref b (+ at 2))  0.0
          (aref b (+ at 3))  1.0
          (aref b (+ at 4))  v0x
          (aref b (+ at 5))  v0y
          (aref b (+ at 6))  v0z
          (aref b (+ at 7))  v0w
          (aref b (+ at 8))  v1x
          (aref b (+ at 9))  v1y
          (aref b (+ at 10)) v1z
          (aref b (+ at 11)) v1w
          (aref b (+ at 12)) v2x
          (aref b (+ at 13)) v2y
          (aref b (+ at 14)) v2z
          (aref b (+ at 15)) v2w
          (aref b (+ at 16)) v3x
          (aref b (+ at 17)) v3y
          (aref b (+ at 18)) v3z
          (aref b (+ at 19)) v3w))
  nil)

(defun dl-chan (col shift)
  (declare (type u32 col) (type (integer 0 24) shift))
  (* (float (logand (ash col (- shift)) 255) 1.0) (/ 1.0 255.0)))

(defun dl-alpha (a)
  (declare (type s32 a))
  (* (float (max 0 (min 255 a)) 1.0) (/ 1.0 255.0)))

(defun dl-emit-solid-tri (x0 y0 c0 a0 x1 y1 c1 a1 x2 y2 c2 a2 &optional (blend +dl-blend-alpha+))
  "Emit one vertex-coloured triangle into the display list."
  (declare (type single-float x0 y0 x1 y1 x2 y2) (type u32 c0 c1 c2) (type s32 a0 a1 a2) (type u8 blend))
  (let ((v (dl-reserve +dl-prog-solid+ blend 0 0 0 0 0 3)))
    (declare (type u32 v))
    (unless (= v #xFFFFFFFF)
      (dl-put-vert v x0 y0 (dl-chan c0 0) (dl-chan c0 8) (dl-chan c0 16) (dl-alpha a0)
                   0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
      (dl-put-vert (+ v 1) x1 y1 (dl-chan c1 0) (dl-chan c1 8) (dl-chan c1 16) (dl-alpha a1)
                   0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
      (dl-put-vert (+ v 2) x2 y2 (dl-chan c2 0) (dl-chan c2 8) (dl-chan c2 16) (dl-alpha a2)
                   0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)))
  nil)

(defun dl-emit-solid-rect (x y w h col a &optional (blend-in 255))
  "Emit an axis-aligned solid rectangle (or record a full-screen opaque hardware clear when first)."
  (declare (type s32 x y w h a) (type u32 col) (type u8 blend-in))
  (when (or (<= a 0) (<= w 0) (<= h 0)) (return-from dl-emit-solid-rect nil))
  (let ((x0 (max x *clip-x0*)) (y0 (max y *clip-y0*))
        (x1 (min (+ x w) *clip-x1*)) (y1 (min (+ y h) *clip-y1*)))
    (declare (type s32 x0 y0 x1 y1))
    (when (or (>= x0 x1) (>= y0 y1)) (return-from dl-emit-solid-rect nil))
    (when (and (>= a 255) (= blend-in 255) (= *dl-bcount* 0) (= *dl-flushes* 0)
               (= x0 0) (= y0 0) (= x1 (the s32 *cv-w*)) (= y1 (the s32 *cv-h*)))
      (setq *dl-has-clear* 1 *dl-clear-col* (logior #xFF000000 (logand col #xFFFFFF)))
      (return-from dl-emit-solid-rect nil))
    (let* ((blend (cond
                    ((/= blend-in 255) blend-in)
                    ((>= a 255) +dl-blend-none+)
                    (t +dl-blend-alpha+)))
           (v (dl-reserve +dl-prog-solid+ blend 0 0 0 0 0 6)))
      (declare (type u8 blend) (type u32 v))
      (unless (= v #xFFFFFFFF)
        (let ((fx0 (float x0 1.0)) (fy0 (float y0 1.0)) (fx1 (float x1 1.0)) (fy1 (float y1 1.0))
              (r (dl-chan col 0)) (g (dl-chan col 8)) (b (dl-chan col 16)) (al (dl-alpha a)))
          (declare (type single-float fx0 fy0 fx1 fy1 r g b al))
          (dl-put-vert v       fx0 fy0 r g b al 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
          (dl-put-vert (+ v 1) fx1 fy0 r g b al 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
          (dl-put-vert (+ v 2) fx1 fy1 r g b al 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
          (dl-put-vert (+ v 3) fx0 fy0 r g b al 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
          (dl-put-vert (+ v 4) fx1 fy1 r g b al 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
          (dl-put-vert (+ v 5) fx0 fy1 r g b al 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)))))
  nil)

(defun dl-emit-sdf-quad (fx0 fy0 fx1 fy1 fill-col fill-a border-col border-a rad bw gap)
  "Emit one analytic SDF rounded-box / bordered-card / frame / disc / ring quad (2 triangles)."
  (declare (type single-float fx0 fy0 fx1 fy1 rad bw gap) (type u32 fill-col border-col) (type s32 fill-a border-a))
  (when (or (<= fx1 fx0) (<= fy1 fy0) (and (<= fill-a 0) (<= border-a 0)))
    (return-from dl-emit-sdf-quad nil))
  (let ((v (dl-reserve +dl-prog-sdf+ +dl-blend-alpha+ 0 0 0 0 0 6)))
    (declare (type u32 v))
    (unless (= v #xFFFFFFFF)
      (let* ((hw (* 0.5 (- fx1 fx0)))
             (hh (* 0.5 (- fy1 fy0)))
             (r (max 0.0 (min rad hw hh)))
             (fr (dl-chan fill-col 0)) (fg (dl-chan fill-col 8)) (fb (dl-chan fill-col 16)) (fa (dl-alpha fill-a))
             (br (dl-chan border-col 0)) (bg (dl-chan border-col 8)) (bb (dl-chan border-col 16)) (ba (dl-alpha border-a)))
        (declare (type single-float hw hh r fr fg fb fa br bg bb ba))
        (dl-put-vert v       fx0 fy0 fr fg fb fa br bg bb ba (- hw) (- hh) hw hh r bw gap 0.0)
        (dl-put-vert (+ v 1) fx1 fy0 fr fg fb fa br bg bb ba hw     (- hh) hw hh r bw gap 0.0)
        (dl-put-vert (+ v 2) fx1 fy1 fr fg fb fa br bg bb ba hw     hh     hw hh r bw gap 0.0)
        (dl-put-vert (+ v 3) fx0 fy0 fr fg fb fa br bg bb ba (- hw) (- hh) hw hh r bw gap 0.0)
        (dl-put-vert (+ v 4) fx1 fy1 fr fg fb fa br bg bb ba hw     hh     hw hh r bw gap 0.0)
        (dl-put-vert (+ v 5) fx0 fy1 fr fg fb fa br bg bb ba (- hw) hh     hw hh r bw gap 0.0))))
  nil)

(defun dl-emit-tex-quad (tex-addr tex-w tex-h tex-gen filter
                         fx0 fy0 fx1 fy1 u0 v0 u1 v1 tint-col tint-a rad feather)
  "Emit one RGBA8 textured quad with tint, optional rounded corners RAD, and horizontal FEATHER."
  (declare (type u32 tex-addr tex-w tex-h tex-gen tint-col) (type u8 filter)
           (type single-float fx0 fy0 fx1 fy1 u0 v0 u1 v1 rad feather) (type s32 tint-a))
  (when (or (= tex-addr 0) (= tex-w 0) (= tex-h 0) (<= tint-a 0) (<= fx1 fx0) (<= fy1 fy0))
    (return-from dl-emit-tex-quad nil))
  (let ((v (dl-reserve +dl-prog-tex+ +dl-blend-alpha+ tex-addr tex-w tex-h tex-gen filter 6)))
    (declare (type u32 v))
    (unless (= v #xFFFFFFFF)
      (let* ((hw (* 0.5 (- fx1 fx0)))
             (hh (* 0.5 (- fy1 fy0)))
             (r (max 0.0 (min rad hw hh)))
             (inv-f (if (> feather 0.0) (/ 1.0 feather) 0.0))
             (tr (dl-chan tint-col 0)) (tg (dl-chan tint-col 8)) (tb (dl-chan tint-col 16)) (ta (dl-alpha tint-a)))
        (declare (type single-float hw hh r inv-f tr tg tb ta))
        (dl-put-vert v       fx0 fy0 tr tg tb ta u0 v0 (- hw) (- hh) hw hh r inv-f 0.0 0.0 0.0 0.0)
        (dl-put-vert (+ v 1) fx1 fy0 tr tg tb ta u1 v0 hw     (- hh) hw hh r inv-f 0.0 0.0 0.0 0.0)
        (dl-put-vert (+ v 2) fx1 fy1 tr tg tb ta u1 v1 hw     hh     hw hh r inv-f 0.0 0.0 0.0 0.0)
        (dl-put-vert (+ v 3) fx0 fy0 tr tg tb ta u0 v0 (- hw) (- hh) hw hh r inv-f 0.0 0.0 0.0 0.0)
        (dl-put-vert (+ v 4) fx1 fy1 tr tg tb ta u1 v1 hw     hh     hw hh r inv-f 0.0 0.0 0.0 0.0)
        (dl-put-vert (+ v 5) fx0 fy1 tr tg tb ta u0 v1 (- hw) hh     hw hh r inv-f 0.0 0.0 0.0 0.0))))
  nil)

;;; ---- RGBA8 shelf-packed glyph atlas (lazily allocated on GPU paths only) -----------------

(declaim (type u32 *atlas-at* *atlas-w* *atlas-h* *atlas-x* *atlas-y* *atlas-row-h* *atlas-gen* *atlas-epoch* *atlas-tried*)
         (type (simple-array u16 (2048)) *gl-ax* *gl-ay*)
         (type (simple-array u32 (2048)) *gl-aep*))

(defparameter *atlas-at* 0)
(defparameter *atlas-w* 0)
(defparameter *atlas-h* 0)
(defparameter *atlas-x* 0)
(defparameter *atlas-y* 0)
(defparameter *atlas-row-h* 0)
(defparameter *atlas-gen* 0)
(defparameter *atlas-epoch* 0)
(defparameter *atlas-tried* 0)
(defvar *gl-ax* (make-array 2048 :element-type 'u16 :initial-element 0))
(defvar *gl-ay* (make-array 2048 :element-type 'u16 :initial-element 0))
(defvar *gl-aep* (make-array 2048 :element-type 'u32 :initial-element 0))

(defun atlas-reset ()
  "Clear shelf packing state (called on glyph-cache reset or atlas wrap)."
  (setq *atlas-x* 0 *atlas-y* 0 *atlas-row-h* 0
        *atlas-epoch* (wrap 32 (+ *atlas-epoch* 1)))
  (when (= *atlas-epoch* 0)
    (setq *atlas-epoch* 1)
    (dotimes (i 2048) (setf (aref *gl-aep* i) 0)))
  (when (and (/= *atlas-at* 0) (> *atlas-w* 0) (> *atlas-h* 0))
    (guest-zero *atlas-at* (* 4 *atlas-w* *atlas-h*))
    (setq *atlas-gen* (wrap 32 (+ *atlas-gen* 1))))
  nil)

(defun atlas-ensure ()
  "Lazily allocate the RGBA8 glyph atlas in staging memory (512x512, else 256x256) -> 1 ready, 0 none."
  (when (/= *atlas-at* 0) (return-from atlas-ensure 1))
  (when (= *atlas-tried* 1) (return-from atlas-ensure 0))
  (setq *atlas-tried* 1)
  (let ((at (stage-alloc (* 4 512 512))) (side 512))
    (declare (type u32 at side))
    (when (= at 0)
      (setq at (stage-alloc (* 4 256 256)) side 256))
    (when (= at 0) (return-from atlas-ensure 0))
    (setq *atlas-at* at *atlas-w* side *atlas-h* side *atlas-epoch* 1 *atlas-gen* 1)
    (guest-zero at (* 4 side side))
    1))

(defun atlas-pack-glyph (slot src w h)
  "Pack 8-bit coverage bitmap SRC (W x H) for glyph SLOT into the RGBA8 atlas -> 1 ok, 0 skip."
  (declare (type u32 slot src w h))
  (when (= (atlas-ensure) 0) (return-from atlas-pack-glyph 0))
  (when (and (/= *atlas-epoch* 0) (= (aref *gl-aep* slot) *atlas-epoch*))
    (return-from atlas-pack-glyph 1))
  (let ((pw (+ w 2)) (ph (+ h 2)))
    (declare (type u32 pw ph))
    (when (or (> pw *atlas-w*) (> ph *atlas-h*)) (return-from atlas-pack-glyph 0))
    (when (> (+ *atlas-x* pw) *atlas-w*)
      (setq *atlas-x* 0 *atlas-y* (+ *atlas-y* *atlas-row-h*) *atlas-row-h* 0))
    (when (> (+ *atlas-y* ph) *atlas-h*)
      (dl-flush-mid)
      (atlas-reset))
    (let ((ax (+ *atlas-x* 1)) (ay (+ *atlas-y* 1)))
      (declare (type u32 ax ay))
      (setq *atlas-x* (+ *atlas-x* pw))
      (when (> ph *atlas-row-h*) (setq *atlas-row-h* ph))
      (dotimes (row h)
        (let ((srow (+ src (* row w)))
              (drow (+ *atlas-at* (* 4 (+ (* (+ ay row) *atlas-w*) ax)))))
          (declare (type u32 srow drow))
          (dotimes (col w)
            (let ((cov (mem-read 8 (+ srow col))))
              (declare (type u32 cov))
              (mem-write 32 (+ drow (* 4 col)) (logior #x00FFFFFF (ash cov 24)) :le)))))
      (setf (aref *gl-ax* slot) (wrap 16 ax)
            (aref *gl-ay* slot) (wrap 16 ay)
            (aref *gl-aep* slot) *atlas-epoch*
            *atlas-gen* (wrap 32 (+ *atlas-gen* 1)))))
  1)
