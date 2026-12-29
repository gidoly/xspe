;;;; msaashade.lisp - host-neutral core:grv MSAA pack/unpack/resolve tests via grvrun (no GPU needed).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds core:msaa-unpack-fp-graph, core:msaa-pack-fp-graph, and core:msaa-resolve-fp-graph
;;;; (src/core/gfx/msaashade.lisp), executes them on the CPU grv interpreter (src/isel/grvrun.lisp),
;;;; and verifies:
;;;;   1. msaa-layout-log2 for 2x (2x1), 4x (2x2), 8x (4x2), and refusal (0) for 3x and 16x
;;;;   2. msaa-unpack-fp-graph (color bit-exact & depth) against explicit hardware coordinate tables
;;;;      (envytools docs/hw/memory/g80-surface.rst) across 2x/4x/8x and banded y0 offsets
;;;;   3. msaa-pack-fp-graph (color bit-exact & depth) across all SampleIDs and full round-trip
;;;;      pack(unpack(ms-image)) == ms-image for both color and depth
;;;;   4. msaa-resolve-fp-graph for :average (exact box mean for 2/4/8 samples),
;;;;      :sample0 (bit-exact uint RGBA), :min-depth, :max-depth, and refusal (0) for 3x and 16x

(in-package :isel)

(defvar *frame* (make-array +gf-size+ :element-type 'u32 :initial-element 0))
(defvar *banks* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *ms-checks* 0)

;; Synthetic 4x4 pixel MSAA image (up to 16 samples per pixel, 4 u32 words per sample)
;; Index: ((((y * 4) + x) * 16) + s) * 4 + c
(defvar *ms-img* (make-array (* 4 4 16 4) :element-type 'u32 :initial-element 0))
;; Synthetic 16x16 single-sampled guest grid (4 u32 words per texel)
;; Index: ((gy * 16) + gx) * 4 + c
(defvar *grid-img* (make-array (* 16 16 4) :element-type 'u32 :initial-element 0))

(defun ms-assert (ok msg)
  (unless ok (error "present_msaashade FAIL: ~A" msg))
  (setq *ms-checks* (+ *ms-checks* 1)))

(defun ms-near (got want eps label)
  (ms-assert (< (abs (- got want)) eps)
             (format nil "~A: got ~,6F want ~,6F" label got want)))

(defun ms-img-at (x y s c)
  (+ (* (+ (* (+ (* y 4) x) 16) s) 4) c))

(defun grid-img-at (gx gy c)
  (+ (* (+ (* gy 16) gx) 4) c))

(defun grvrun-sample (frame imm n mask)
  (declare (type (simple-array u32 (8192)) frame) (type u32 imm n mask) (ignore n))
  (let* ((flags (logand (ash imm -16) #xFF))
         (what (logand (ash imm -24) 7))
         (ms-p (if (logtest flags 8) 1 0)))
    (ms-assert (= what 1) "msaashade uses texel fetch (what=1)")
    (dotimes (l 8)
      (when (logbitp l mask)
        (let ((ix (aref frame (+ +gf-sarg+ (* 8 0) l)))
              (iy (aref frame (+ +gf-sarg+ (* 8 1) l)))
              (s  (aref frame (+ +gf-sarg+ (* 8 3) l))))
          (dotimes (c 4)
            (let ((v (if (= ms-p 1)
                         (if (and (< ix 4) (< iy 4) (< s 16))
                             (aref *ms-img* (ms-img-at ix iy s c))
                             0)
                         (if (and (< ix 16) (< iy 16))
                             (aref *grid-img* (grid-img-at ix iy c))
                             0))))
              (setf (aref frame (+ +gf-sres+ (* 8 c) l)) v)))))))
  nil)

(defun ms-set-cb (lgx lgy y0)
  (setf (aref *banks* 0) lgx
        (aref *banks* 1) lgy
        (aref *banks* 2) y0))

(defun ms-run-frag (fx fy sid)
  (dotimes (i +gf-size+) (setf (aref *frame* i) 0))
  (setf (aref *frame* +gf-ctl+) 1
        (aref *frame* (+ +gf-ctl+ 1)) 1
        (aref *frame* (+ +gf-in+ 0)) (f32-bits fx)
        (aref *frame* (+ +gf-in+ 8)) (f32-bits fy)
        (aref *frame* (+ +gf-in+ (* 4 8))) sid)
  (setq *gr-mem-ok* 1 *grvrun-undefined* 0)
  (ms-assert (= (grvrun *frame* *banks*) 0) "grvrun executes msaa graph")
  (ms-assert (= *grvrun-undefined* 0) "no undefined values in msaa graph")
  (values (aref *frame* (+ +gf-out+ 0))
          (aref *frame* (+ +gf-out+ 8))
          (aref *frame* (+ +gf-out+ 16))
          (aref *frame* (+ +gf-out+ 24))))

;; 1. Verify msaa-layout-log2 (supported 2x/4x/8x and refused 1x/3x/16x)
(dolist (spec '((2 1 0) (4 1 1) (8 2 1)))
  (multiple-value-bind (lx ly) (msaa-layout-log2 (first spec))
    (ms-assert (and (= lx (second spec)) (= ly (third spec)))
               (format nil "msaa-layout-log2 ~D" (first spec)))))
(dolist (bad '(1 3 16))
  (multiple-value-bind (lx ly) (msaa-layout-log2 bad)
    (ms-assert (and (= lx 0) (= ly 0))
               (format nil "msaa-layout-log2 refuses ~D" bad)))
  (dolist (mode (list +msaa-resolve-average+ +msaa-resolve-sample0+
                      +msaa-resolve-min-depth+ +msaa-resolve-max-depth+))
    (ms-assert (= (msaa-resolve-fp-graph bad mode) 0)
               (format nil "msaa-resolve-fp-graph refuses ~D mode ~D" bad mode))))

;; 2. Populate synthetic 4x4x16 MSAA image with unique bit-exact patterns per (x, y, s, c)
(dotimes (y 4)
  (dotimes (x 4)
    (dotimes (s 16)
      (dotimes (c 4)
        (setf (aref *ms-img* (ms-img-at x y s c))
              (logior (ash (+ y 1) 24) (ash (+ x 1) 16) (ash s 8) (+ #xA0 c)))))))

;; 3. Unpack + Pack bit-exact color round-trip across 2x (2x1), 4x (2x2), 8x (4x2) (including banded y0)
;; Explicit documented hardware sample coordinate tables (envytools docs/hw/memory/g80-surface.rst):
;;   MS2 [2x1]: 0=(0,0), 1=(1,0)
;;   MS4 [2x2]: 0=(0,0), 1=(1,0), 2=(0,1), 3=(1,1)
;;   MS8 [4x2]: 0=(0,0), 1=(1,0), 2=(0,1), 3=(1,1), 4=(2,0), 5=(3,0), 6=(2,1), 7=(3,1)
(dolist (entry '((2 ((0 0) (1 0)))
                 (4 ((0 0) (1 0) (0 1) (1 1)))
                 (8 ((0 0) (1 0) (0 1) (1 1) (2 0) (3 0) (2 1) (3 1)))))
  (let ((samples (first entry))
        (coords (second entry)))
    (multiple-value-bind (lgx lgy) (msaa-layout-log2 samples)
      (let* ((gw (ash 4 lgx))
             (gh (ash 4 lgy))
             (half-h (ash gh -1)))
        ;; Build unpack color graph once
        (ms-assert (= (msaa-unpack-fp-graph 0) 1) "msaa-unpack-fp-graph color builds")
        (grvrun-prepare)
        ;; Band 0: rows [0, half-h), y0 = 0
        (ms-set-cb lgx lgy 0)
        (dotimes (gy half-h)
          (dotimes (gx gw)
            (multiple-value-bind (r g b a) (ms-run-frag (+ (float gx 1.0) 0.5) (+ (float gy 1.0) 0.5) 0)
              (setf (aref *grid-img* (grid-img-at gx gy 0)) r
                    (aref *grid-img* (grid-img-at gx gy 1)) g
                    (aref *grid-img* (grid-img-at gx gy 2)) b
                    (aref *grid-img* (grid-img-at gx gy 3)) a))))
        ;; Band 1: rows [half-h, gh), y0 = half-h (tests banded readback!)
        (ms-set-cb lgx lgy half-h)
        (dotimes (ry (- gh half-h))
          (let ((gy (+ half-h ry)))
            (dotimes (gx gw)
              (multiple-value-bind (r g b a) (ms-run-frag (+ (float gx 1.0) 0.5) (+ (float ry 1.0) 0.5) 0)
                (setf (aref *grid-img* (grid-img-at gx gy 0)) r
                      (aref *grid-img* (grid-img-at gx gy 1)) g
                      (aref *grid-img* (grid-img-at gx gy 2)) b
                      (aref *grid-img* (grid-img-at gx gy 3)) a)))))
        ;; Verify hardware grid layout against explicit documented sample coordinate table
        (dotimes (y 4)
          (dotimes (x 4)
            (dotimes (s samples)
              (let* ((xy (nth s coords))
                     (gx (+ (ash x lgx) (first xy)))
                     (gy (+ (ash y lgy) (second xy))))
                (dotimes (c 4)
                  (ms-assert (= (aref *grid-img* (grid-img-at gx gy c))
                                (aref *ms-img* (ms-img-at x y s c)))
                             (format nil "unpack color ~Dx (~D,~D,s=~D,c=~D)" samples x y s c)))))))
        ;; Pack color back from grid -> verify bit-exact round-trip
        (ms-assert (= (msaa-pack-fp-graph 0) 1) "msaa-pack-fp-graph color builds")
        (grvrun-prepare)
        (ms-set-cb lgx lgy 0)
        (dotimes (y 4)
          (dotimes (x 4)
            (dotimes (s samples)
              (multiple-value-bind (r g b a) (ms-run-frag (+ (float x 1.0) 0.5) (+ (float y 1.0) 0.5) s)
                (ms-assert (= r (aref *ms-img* (ms-img-at x y s 0))) "pack color R round-trip")
                (ms-assert (= g (aref *ms-img* (ms-img-at x y s 1))) "pack color G round-trip")
                (ms-assert (= b (aref *ms-img* (ms-img-at x y s 2))) "pack color B round-trip")
                (ms-assert (= a (aref *ms-img* (ms-img-at x y s 3))) "pack color A round-trip")))))))))

;; 4. Depth unpack + depth pack round-trip (4x MSAA)
(dotimes (y 4)
  (dotimes (x 4)
    (dotimes (s 4)
      (let ((d (/ (float (+ (* y 16) (* x 4) s 1) 1.0) 65.0)))
        (setf (aref *ms-img* (ms-img-at x y s 0)) (f32-bits d))))))
(ms-assert (= (msaa-unpack-fp-graph 1) 1) "msaa-unpack-fp-graph depth builds")
(grvrun-prepare)
(ms-set-cb 1 1 0)
(dotimes (gy 8)
  (dotimes (gx 8)
    (multiple-value-bind (d0 _1 _2 _3) (ms-run-frag (+ (float gx 1.0) 0.5) (+ (float gy 1.0) 0.5) 0)
      (declare (ignore _1 _2 _3))
      (setf (aref *grid-img* (grid-img-at gx gy 0)) d0))))
(ms-assert (= (msaa-pack-fp-graph 1) 1) "msaa-pack-fp-graph depth builds")
(grvrun-prepare)
(ms-set-cb 1 1 0)
(dotimes (y 4)
  (dotimes (x 4)
    (dotimes (s 4)
      (multiple-value-bind (d0 _1 _2 _3) (ms-run-frag (+ (float x 1.0) 0.5) (+ (float y 1.0) 0.5) s)
        (declare (ignore _1 _2 _3))
        (ms-assert (= d0 (aref *ms-img* (ms-img-at x y s 0))) "pack depth round-trip")))))

;; 5. Resolve: average (2x, 4x, 8x), sample0 (raw uint), min-depth, max-depth
(dolist (samples '(2 4 8))
  (let ((sr 0.0) (sg 0.0) (sb 0.0) (sa 0.0))
    (dotimes (s samples)
      (let ((vr (* 0.05 (float (+ s 1) 1.0)))
            (vg (* 0.04 (float (+ s 2) 1.0)))
            (vb (* 0.03 (float (+ s 3) 1.0)))
            (va (* 0.02 (float (+ s 4) 1.0))))
        (setq sr (+ sr vr) sg (+ sg vg) sb (+ sb vb) sa (+ sa va))
        (setf (aref *ms-img* (ms-img-at 2 1 s 0)) (f32-bits vr)
              (aref *ms-img* (ms-img-at 2 1 s 1)) (f32-bits vg)
              (aref *ms-img* (ms-img-at 2 1 s 2)) (f32-bits vb)
              (aref *ms-img* (ms-img-at 2 1 s 3)) (f32-bits va))))
    (ms-assert (= (msaa-resolve-fp-graph samples +msaa-resolve-average+) 1) "resolve average builds")
    (grvrun-prepare)
    (multiple-value-bind (r g b a) (ms-run-frag 2.5 1.5 0)
      (let ((inv (/ 1.0 (float samples 1.0))))
        (ms-near (bits-f32 r) (* sr inv) 1e-5 (format nil "resolve avg ~Dx R" samples))
        (ms-near (bits-f32 g) (* sg inv) 1e-5 (format nil "resolve avg ~Dx G" samples))
        (ms-near (bits-f32 b) (* sb inv) 1e-5 (format nil "resolve avg ~Dx B" samples))
        (ms-near (bits-f32 a) (* sa inv) 1e-5 (format nil "resolve avg ~Dx A" samples))))))

;; Sample0 raw uint resolve
(setf (aref *ms-img* (ms-img-at 1 2 0 0)) #xDEADBEEF
      (aref *ms-img* (ms-img-at 1 2 0 1)) #xCAFEBABE
      (aref *ms-img* (ms-img-at 1 2 0 2)) #x12345678
      (aref *ms-img* (ms-img-at 1 2 0 3)) #x87654321)
(ms-assert (= (msaa-resolve-fp-graph 4 +msaa-resolve-sample0+) 1) "resolve sample0 builds")
(grvrun-prepare)
(multiple-value-bind (r g b a) (ms-run-frag 1.5 2.5 0)
  (ms-assert (and (= r #xDEADBEEF) (= g #xCAFEBABE) (= b #x12345678) (= a #x87654321))
             "resolve sample0 bit-exact"))

;; Min/Max depth resolve (8x)
(let ((depths '(0.75 0.125 0.90 0.50 0.25 0.0625 0.99 0.40)))
  (let ((s 0))
    (dolist (d depths)
      (setf (aref *ms-img* (ms-img-at 3 3 s 0)) (f32-bits d))
      (setq s (+ s 1))))
  (ms-assert (= (msaa-resolve-fp-graph 8 +msaa-resolve-min-depth+) 1) "resolve min-depth builds")
  (grvrun-prepare)
  (multiple-value-bind (dmin _1 _2 _3) (ms-run-frag 3.5 3.5 0)
    (declare (ignore _1 _2 _3))
    (ms-near (bits-f32 dmin) 0.0625 1e-6 "resolve min-depth 8x"))
  (ms-assert (= (msaa-resolve-fp-graph 8 +msaa-resolve-max-depth+) 1) "resolve max-depth builds")
  (grvrun-prepare)
  (multiple-value-bind (dmax _1 _2 _3) (ms-run-frag 3.5 3.5 0)
    (declare (ignore _1 _2 _3))
    (ms-near (bits-f32 dmax) 0.99 1e-6 "resolve max-depth 8x")))

(format t "present_msaashade: all checks passed (~D checks)~%" *ms-checks*)
