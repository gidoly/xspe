;;;; gxgrv.lisp - host-neutral core:gx-tev-*-graph adapter for raw GPU and software rasterizer presenters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bridges CORE:GX-TEV-VS-GRAPH / CORE:GX-TEV-FP-GRAPH (src/core/gfx/gxtev.lisp) to:
;;;;   1. Shared PRESENT-GRV-FP-* / PRESENT-GRV-VP-* hooks consumed by raw GPU rasterizers
;;;;      (rsxraster.lisp, am3d.lisp, a8raster.lisp) and CPU lanes (swlanes.lisp).
;;;;   2. Compute-buffer adaptation (PRESENT-GX-GRV-TO-COMPUTE) for compute-channel raw GPU
;;;;      presenters (nvframe.lisp / nvgrv.lisp via GRVNV, amframe.lisp via GRVRDNA):
;;;;        binding 0: 40 u32 words per pixel (inputs 0..9 as 10 x vec4 f32 bits)
;;;;        binding 1:  4 u32 words per pixel (output RGBA f32 bits)
;;;;        binding 2:  1 u32 word  per pixel (kill flag: 1 killed, 0 live)
;;;;        binding 3: GX draw words (packed when CBANK-AS-BUF = 1; else cbank 1)

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(present-gx-grv-set present-gx-grv-set-word present-gx-grv-copy-words
            present-gx-grv-fp-hash present-gx-grv-fp-graph present-gx-grv-fp-constants
            present-gx-grv-fp-input present-gx-grv-fp-writes-depth present-gx-grv-fp-refusal
            present-gx-grv-vp-hash present-gx-grv-vp-graph present-gx-grv-vp-constants
            present-gx-grv-to-compute)))

(define-grv-tables u32 0 (*gxgrv-map* :nodes))
(declaim (type core:gfx *gxgrv-gfx*)
         (type (simple-array u32 (#.core:+gx-draw-words+)) *gxgrv-words*)
         (type u32 *gxgrv-why*))
(defvar *gxgrv-gfx* (make-gfx))
(defvar *gxgrv-words* (make-array core:+gx-draw-words+ :element-type 'u32 :initial-element 0))
(defparameter *gxgrv-why* 0)

(defun present-gx-grv-set-word (k val)
  "Store GX draw word K into the active host-neutral GX TEV draw block."
  (declare (type u32 k val))
  (when (< k core:+gx-draw-words+)
    (setf (aref *gxgrv-words* k) val))
  nil)

(defun present-gx-grv-copy-words (src)
  "Copy the active GX draw words from u32 array SRC into the active GX TEV draw block."
  (declare (type (simple-array u32 (#.core:+gx-draw-words+)) src))
  (dotimes (k (core:gx-draw-count *gxgrv-gfx*))
    (setf (aref *gxgrv-words* k) (aref src k)))
  nil)

(defun present-gx-grv-set (g)
  "Copy TEV stages, swap tables, and alpha-test state from GFX state G into the active GX TEV context."
  (declare (type core:gfx g))
  (let ((dst *gxgrv-gfx*)
        (n (max 1 (min 16 (gfx-ref g tev-stage count)))))
    (declare (type u32 n))
    (setf (gfx-ref dst tev-stage count) n)
    (dotimes (s n)
      (setf (gfx-ref dst tev-stage s color-a) (gfx-ref g tev-stage s color-a)
            (gfx-ref dst tev-stage s color-b) (gfx-ref g tev-stage s color-b)
            (gfx-ref dst tev-stage s color-c) (gfx-ref g tev-stage s color-c)
            (gfx-ref dst tev-stage s color-d) (gfx-ref g tev-stage s color-d)
            (gfx-ref dst tev-stage s color-bias) (gfx-ref g tev-stage s color-bias)
            (gfx-ref dst tev-stage s color-sub) (gfx-ref g tev-stage s color-sub)
            (gfx-ref dst tev-stage s color-clamp) (gfx-ref g tev-stage s color-clamp)
            (gfx-ref dst tev-stage s color-scale) (gfx-ref g tev-stage s color-scale)
            (gfx-ref dst tev-stage s color-dest) (gfx-ref g tev-stage s color-dest)
            (gfx-ref dst tev-stage s alpha-a) (gfx-ref g tev-stage s alpha-a)
            (gfx-ref dst tev-stage s alpha-b) (gfx-ref g tev-stage s alpha-b)
            (gfx-ref dst tev-stage s alpha-c) (gfx-ref g tev-stage s alpha-c)
            (gfx-ref dst tev-stage s alpha-d) (gfx-ref g tev-stage s alpha-d)
            (gfx-ref dst tev-stage s alpha-bias) (gfx-ref g tev-stage s alpha-bias)
            (gfx-ref dst tev-stage s alpha-sub) (gfx-ref g tev-stage s alpha-sub)
            (gfx-ref dst tev-stage s alpha-clamp) (gfx-ref g tev-stage s alpha-clamp)
            (gfx-ref dst tev-stage s alpha-scale) (gfx-ref g tev-stage s alpha-scale)
            (gfx-ref dst tev-stage s alpha-dest) (gfx-ref g tev-stage s alpha-dest)
            (gfx-ref dst tev-stage s konst-color) (gfx-ref g tev-stage s konst-color)
            (gfx-ref dst tev-stage s konst-alpha) (gfx-ref g tev-stage s konst-alpha)
            (gfx-ref dst tev-stage s ras) (gfx-ref g tev-stage s ras)
            (gfx-ref dst tev-stage s ras-swap) (gfx-ref g tev-stage s ras-swap)
            (gfx-ref dst tev-stage s tex-swap) (gfx-ref g tev-stage s tex-swap)
            (gfx-ref dst tev-stage s texture) (gfx-ref g tev-stage s texture)
            (gfx-ref dst tev-stage s coordinate) (gfx-ref g tev-stage s coordinate)
            (gfx-ref dst tev-stage s texture-enable) (gfx-ref g tev-stage s texture-enable)
            (gfx-ref dst tev-stage s indirect) (gfx-ref g tev-stage s indirect)
            (gfx-ref dst tev-stage s ind-coord) (gfx-ref g tev-stage s ind-coord)
            (gfx-ref dst tev-stage s ind-bias) (gfx-ref g tev-stage s ind-bias)))
    (dotimes (i 4)
      (setf (gfx-ref dst tev-swap i r) (gfx-ref g tev-swap i r)
            (gfx-ref dst tev-swap i g) (gfx-ref g tev-swap i g)
            (gfx-ref dst tev-swap i b) (gfx-ref g tev-swap i b)
            (gfx-ref dst tev-swap i a) (gfx-ref g tev-swap i a)))
    (setf (gfx-ref dst tev-alpha enable) (gfx-ref g tev-alpha enable)
          (gfx-ref dst tev-alpha compare0) (gfx-ref g tev-alpha compare0)
          (gfx-ref dst tev-alpha compare1) (gfx-ref g tev-alpha compare1)
          (gfx-ref dst tev-alpha logic) (gfx-ref g tev-alpha logic)
          (gfx-ref dst tev-fog type) (gfx-ref g tev-fog type)
          (gfx-ref dst tev-fog proj) (gfx-ref g tev-fog proj)))
  nil)

;;; ---- shared PRESENT-GRV-FP-* / PRESENT-GRV-VP-* implementations ----------------------------------

(defmacro gxgrv-float-p ()
  "1 when the active GPU host uses a float-only fragment ALU (NV47/RSX), 0 otherwise."
  (if (member :gpu-rsx (getf (core:find-model 'core::build nil) :features)) 1 0))

(defun present-gx-grv-fp-hash ()
  "64-bit identity hash of the active GX TEV fragment graph."
  (let ((h (core:gx-tev-key *gxgrv-gfx*)))
    (declare (type u64 h))
    (if (= h 0) 1 h)))

(defun present-gx-grv-fp-graph ()
  "Build the active GX TEV fragment graph via core:gx-tev-fp-graph -> 1 ok, 0 refused."
  (setq *gxgrv-why* 0)
  (let ((ok (core:gx-tev-fp-graph *gxgrv-gfx* 1 (gxgrv-float-p))))
    (declare (type u32 ok))
    (when (= ok 0) (setq *gxgrv-why* 1))
    ok))

(defun present-gx-grv-fp-constants (banks &optional (float-p (gxgrv-float-p)))
  "Populate constant bank 1 (offset 2048) with the active GX draw words (34 f32 words on float-only GPUs,
   21 packed words otherwise, then the indirect transforms in either layout)."
  (declare (type (simple-array u32 (4096)) banks) (type u8 float-p))
  (if (= float-p 1)
      (progn
        (dotimes (k 16)
          (let ((s (sext 11 (ldb (byte 11 0) (aref *gxgrv-words* k)))))
            (declare (type (signed-byte 32) s))
            (setf (aref banks (+ 2048 k)) (f32-bits (float s 1.0)))))
        (dotimes (k 4)
          (let ((w (aref *gxgrv-words* (+ 16 k))))
            (declare (type u32 w))
            (dotimes (i 4)
              (setf (aref banks (+ 2048 16 (* 4 k) i))
                    (f32-bits (float (ldb (byte 8 (* 8 i)) w) 1.0))))))
        (let ((refs (aref *gxgrv-words* 20)))
          (declare (type u32 refs))
          (setf (aref banks (+ 2048 32)) (f32-bits (float (ldb (byte 8 0) refs) 1.0))
                (aref banks (+ 2048 33)) (f32-bits (float (ldb (byte 8 8) refs) 1.0))))
        (dotimes (k (- (core:gx-draw-count *gxgrv-gfx*) core:+gx-ind-base+))
          (setf (aref banks (+ 2048 core:+gx-ind-float-base+ k))
                (aref *gxgrv-words* (+ core:+gx-ind-base+ k)))))
      (dotimes (k (core:gx-draw-count *gxgrv-gfx*))
        (setf (aref banks (+ 2048 k)) (aref *gxgrv-words* k))))
  nil)

(defun present-gx-grv-fp-input (input back)
  "Map GX fragment inputs 0..9 (col0, col1, texcoord 0..7) to varying slots 0..9."
  (declare (type u32 input back) (ignore back))
  (if (< input 10) input 255))

(defun present-gx-grv-fp-writes-depth ()
  "GX TEV fragment stages do not override fragment depth."
  0)

(defun present-gx-grv-fp-refusal ()
  (host-write-string "gxgrv why ") (host-write-udec *gxgrv-why*)
  nil)

(defun present-gx-grv-vp-hash ()
  "Fixed identity hash for GX's passthrough vertex graph."
  #x47585653)

(defun present-gx-grv-vp-graph ()
  "Build GX's passthrough vertex graph via core:gx-tev-vs-graph -> 1 ok, 0 refused."
  (core:gx-tev-vs-graph))

(defun present-gx-grv-vp-constants (banks)
  (declare (type (simple-array u32 (4096)) banks) (ignore banks))
  nil)

;;; ---- compute-channel adaptation for raw compute GPUs (nvframe/nvgrv, amframe) --------------------

(define-grv-tables u32 0 (*gxc-kind* :nodes) (*gxc-type* :nodes) (*gxc-a0* :nodes) (*gxc-a1* :nodes)
  (*gxc-a2* :nodes) (*gxc-nargs* :nodes))
(define-grv-tables u64 0 (*gxc-imm* :nodes))

(defun present-gx-grv-to-compute (g &optional (cbank-as-buf 1))
  "Build core:gx-tev-fp-graph for GFX state G and adapt graphics I/O to a compute grv kernel -> 1 ok, 0 refused.
   Refuses graphs containing texture sample nodes (raw compute hosts without TMU descriptors use CPU/TMU paths).
   Layout: binding 0 = inputs (40 u32/pixel), binding 1 = RGBA outputs (4 u32/pixel), binding 2 = kill flag (1 u32/pixel),
   binding 3 = packed draw words (when CBANK-AS-BUF = 1; else cbank 1)."
  (declare (type core:gfx g) (type u8 cbank-as-buf))
  (setq *gxgrv-why* 0)
  (when (= (core:gx-tev-fp-graph g 1) 0)
    (setq *gxgrv-why* 1)
    (return-from present-gx-grv-to-compute 0))
  (core::grv-dead)
  (let ((n core::*grv-n*))
    (declare (type u32 n))
    (dotimes (x n)
      (when (core::grv-live-p x)
        (let ((k (aref core::*grv-kind* x)))
          (declare (type u32 k))
          (when (= k (core::grv-kind "sample"))
            (setq *gxgrv-why* 2)
            (return-from present-gx-grv-to-compute 0))
          (setf (aref *gxc-kind* x) k
                (aref *gxc-type* x) (aref core::*grv-type* x)
                (aref *gxc-nargs* x) (aref core::*grv-nargs* x)
                (aref *gxc-imm* x) (aref core::*grv-imm* x)
                (aref *gxc-a0* x) (if (> (aref core::*grv-nargs* x) 0) (core::grv-arg-of x 0) 0)
                (aref *gxc-a1* x) (if (> (aref core::*grv-nargs* x) 1) (core::grv-arg-of x 1) 0)
                (aref *gxc-a2* x) (if (> (aref core::*grv-nargs* x) 2) (core::grv-arg-of x 2) 0))))
      (unless (core::grv-live-p x)
        (setf (aref *gxc-kind* x) #xFFFFFFFF)))
    (core::grv-reset)
    (let* ((st0 (core::grv "state0" :imm 0))
           (st st0)
           (gid (core::grv "group-id" :imm 0))
           (lid (core::grv "local-id" :imm 0))
           (tid (core::grv "add" (core::grv "mul" gid (core::grv "const" :imm 64)) lid))
           (in-base (core::grv "mul" tid (core::grv "const" :imm 160)))
           (out-base (core::grv "mul" tid (core::grv "const" :imm 16)))
           (kill-off (core::grv "shl" tid (core::grv "const" :imm 2)))
           (kill-node (core::grv "const" :imm 0)))
      (declare (type u32 st0 st gid lid tid in-base out-base kill-off kill-node))
      (dotimes (x n)
        (let ((k (aref *gxc-kind* x)))
          (declare (type u32 k))
          (unless (= k #xFFFFFFFF)
            (cond
              ((= k (core::grv-kind "state0"))
               (setf (aref *gxgrv-map* x) st0))
              ((= k (core::grv-kind "const"))
               (setf (aref *gxgrv-map* x)
                     (core::grv-node k (aref *gxc-type* x) (aref *gxc-imm* x) 0 0 0 0)))
              ((= k (core::grv-kind "input"))
               (let* ((slot (wrap 32 (aref *gxc-imm* x)))
                      (off (core::grv "add" in-base (core::grv "const" :imm (* 4 slot))))
                      (ld (core::grv "load" st0 off :imm 0)))
                 (declare (type u32 slot off ld))
                 (setf (aref *gxgrv-map* x) ld)))
              ((= k (core::grv-kind "cbank"))
               (if (= cbank-as-buf 1)
                   (let* ((idx (aref *gxgrv-map* (aref *gxc-a0* x)))
                          (off (core::grv "shl" idx (core::grv "const" :imm 2)))
                          (ld (core::grv "load" st0 off :imm 3)))
                     (declare (type u32 idx off ld))
                     (setf (aref *gxgrv-map* x) ld))
                   (setf (aref *gxgrv-map* x)
                         (core::grv-node k (aref *gxc-type* x) (aref *gxc-imm* x)
                                        (aref *gxgrv-map* (aref *gxc-a0* x)) 0 0 1))))
              ((= k (core::grv-kind "kill"))
               (let ((pred (aref *gxgrv-map* (aref *gxc-a1* x))))
                 (declare (type u32 pred))
                 (setq kill-node (core::grv "select" pred (core::grv "const" :imm 1) kill-node))
                 (setf (aref *gxgrv-map* x) st)))
              ((= k (core::grv-kind "output"))
               (let* ((comp (wrap 32 (aref *gxc-imm* x)))
                      (val (aref *gxgrv-map* (aref *gxc-a1* x)))
                      (off (core::grv "add" out-base (core::grv "const" :imm (* 4 comp)))))
                 (declare (type u32 comp val off))
                 (setq st (core::grv "store" st off val :imm 1))
                 (setf (aref *gxgrv-map* x) st)))
              (t
               (let* ((na (aref *gxc-nargs* x))
                      (a0 (if (> na 0) (aref *gxgrv-map* (aref *gxc-a0* x)) 0))
                      (a1 (if (> na 1) (aref *gxgrv-map* (aref *gxc-a1* x)) 0))
                      (a2 (if (> na 2) (aref *gxgrv-map* (aref *gxc-a2* x)) 0)))
                 (declare (type u32 na a0 a1 a2))
                 (setf (aref *gxgrv-map* x)
                       (core::grv-node k (aref *gxc-type* x) (aref *gxc-imm* x) a0 a1 a2 na))))))))
      (setq st (core::grv "store" st kill-off kill-node :imm 2))
      (core::grv-root st)))
  (if (= core::*grv-full* 0) 1 (progn (setq *gxgrv-why* 3) 0)))

(defmacro define-gx-grv-nv-bridge ()
  (let* ((p (find-package :present))
         (comp (and p (find-symbol "PRESENT-NV-COMPILE-GRV" p))))
    (when (and comp (fboundp comp))
      `(defun present-nv-compile-gx-tev (g &optional (cbank-as-buf 1))
         "Compile core:gx-tev-fp-graph for GFX state G onto the raw NVIDIA compute channel -> SASS bytes or 0."
         (declare (type core:gfx g) (type u8 cbank-as-buf))
         (if (= (present-gx-grv-to-compute g cbank-as-buf) 0)
             0
             (,comp))))))
(define-gx-grv-nv-bridge)
