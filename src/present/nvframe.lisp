;;;; nvframe.lisp - the presenter where direct NVIDIA D3DKMT is the GPU host (XSPE_GPU=d3dkmt_nv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Opens the NVIDIA WDDM adapter directly through gdi32.dll D3DKMT thunks (src/isa/sm89/kmd.lisp,
;;;; tools/ctil/resolute/d3dkmt_nv), queries driver identity, VRAM and telemetry over private KMD
;;;; escapes ([NVDRIVER-WIN] wddm.rs), and shows pictures on the platform's screen (vdhosts.lisp).

(in-package :present)

(defconstant +nv-pic-max+ 2073600 "1920 x 1080")
(declaim (type u8 *nv-open* *nv-screen* *nv-gpu*)
         (type u32 *nv-pic-w* *nv-pic-h* *nv-shown-w* *nv-shown-h* *nv-clears* *nv-skipped* *nv-uploads*)
         (type u64 *nv-frames*))
(defparameter *nv-open* 0)
(defparameter *nv-screen* 0)
(defparameter *nv-gpu* 0)
(defparameter *nv-pic-w* 0)
(defparameter *nv-pic-h* 0)
(defparameter *nv-shown-w* 640)
(defparameter *nv-shown-h* 480)
(defparameter *nv-clears* 0)
(defparameter *nv-skipped* 0)
(defparameter *nv-uploads* 0)
(defparameter *nv-frames* 0)

;; Extra accessors for presentgen.lisp beyond vdhosts.lisp's PRESENT struct.
(defmacro pr-draws (p) (declare (ignore p)) '0)
(defmacro pr-skipped (p) (declare (ignore p)) '*nv-skipped*)
(defmacro pr-uploads (p) (declare (ignore p)) '*nv-uploads*)

(declaim (type (simple-array u32 (2073600)) *nv-pic*))
(defvar *nv-pic* (make-array 2073600 :element-type 'u32 :initial-element 0))
(defvar *nv-kmd* (make-d3dkmt-nv))
(declaim (type d3dkmt-nv *nv-kmd*))

(defun nv-gpu-open ()
  "Open the NVIDIA WDDM adapter via D3DKMT and query identity, VRAM and telemetry -> 1, or 0."
  (let ((g *nv-kmd*))
    (when (= (d3dkmt-nv-open g) 0)
      (host-write-string "present: d3dkmt_nv: no NVIDIA WDDM adapter opened (status ")
      (host-write-hex (wrap 32 (host-d3dkmt-nv-last-status)) 8)
      (host-write-string ")")
      (host-newline)
      (return-from nv-gpu-open 0))
    (d3dkmt-nv-query-umdriverprivate g)
    (d3dkmt-nv-query-adapter-info-kmd g)
    (d3dkmt-nv-query-vram g)
    (d3dkmt-nv-query-telemetry g)
    (host-write-string "present: d3dkmt_nv: device ")
    (host-write-hex (d3dnv-vendor g) 4)
    (host-write-string ":")
    (host-write-hex (d3dnv-device g) 4)
    (host-write-string " driver ")
    (host-write-udec (d3dnv-drv-ver g))
    (host-write-string " vram ")
    (host-write-udec (floor (d3dnv-total-vram-kb g) 1024))
    (host-write-string " MiB")
    (host-newline)
    1))

(defun present-open (width height mode)
  "Open screen and D3DKMT NVIDIA adapter -> 0, or negative screen error."
  (declare (type u32 width height mode))
  (when (= *nv-open* 1)
    (return-from present-open 0))
  (let ((r (host-scr-open width height (logand mode 3))))
    (declare (type s32 r))
    (unless (= r 0)
      (return-from present-open r)))
  (setq *nv-open* 1 *nv-screen* 1 *nv-frames* 0 *nv-clears* 0 *nv-skipped* 0)
  (setf (pr-open *present*) 1 (pr-frames *present*) 0)
  (setq *nv-gpu* (nv-gpu-open))
  0)

(defun present-clear (p gfx)
  "Record a clear (D3DKMT channel pushbuffer clears are not wired in this backend step yet)."
  (declare (ignore p gfx))
  (setq *nv-clears* (wrap 32 (+ *nv-clears* 1)))
  nil)

(defun present-skip (p reason)
  "Count an unlowered draw."
  (declare (type u32 reason) (ignore p reason))
  (setq *nv-skipped* (wrap 32 (+ *nv-skipped* 1)))
  nil)

(defun present-pair-summary ()
  "Print counts when closing."
  (host-write-string "present: d3dkmt_nv: gpu ")
  (host-write-string (if (= *nv-gpu* 1) "on" "off"))
  (host-write-string ", clears ") (host-write-udec *nv-clears*)
  (host-write-string ", draws skipped ") (host-write-udec *nv-skipped*)
  (host-write-string ", frames ") (host-write-udec *nv-frames*)
  (host-newline)
  nil)

(defun present-video-mode (width height aspect-w aspect-h)
  (declare (type u32 width height aspect-w aspect-h) (ignore width height aspect-w aspect-h))
  nil)

(defun present-poll ()
  (if (= *nv-screen* 1) (if (= (host-scr-poll) 1) 1 0) 0))

(defun present-picture (width height)
  (declare (type u32 width height))
  (if (or (= *nv-open* 0) (= width 0) (= height 0) (> width 1920) (> (* width height) +nv-pic-max+))
      0
      (progn (setq *nv-pic-w* width *nv-pic-h* height) 1)))

(defmacro present-picture-put (i rgba)
  `(setf (aref *nv-pic* ,i) (wrap 32 ,rgba)))

(defun present-picture-guest (ea)
  (declare (type u32 ea))
  (dotimes (i (* *nv-pic-w* *nv-pic-h*))
    (setf (aref *nv-pic* i) (mem-read 32 (wrap 32 (+ ea (* 4 i))) :le)))
  nil)

(defun nv-screen-show (w h)
  (declare (type u32 w h))
  (setq *nv-shown-w* w *nv-shown-h* h *nv-frames* (+ *nv-frames* 1))
  (setf (pr-frames *present*) *nv-frames*)
  (when (= *nv-screen* 1)
    (host-scr-show w h))
  nil)

(defun present-show ()
  (when (= *nv-open* 1)
    (host-scr-begin *nv-pic-w* *nv-pic-h*)
    (dotimes (i (* *nv-pic-w* *nv-pic-h*))
      (host-scr-put i (aref *nv-pic* i)))
    (nv-screen-show *nv-pic-w* *nv-pic-h*))
  nil)

(defun present-show-black ()
  (when (= *nv-open* 1)
    (host-scr-begin *nv-shown-w* *nv-shown-h*)
    (dotimes (i (* *nv-shown-w* *nv-shown-h*))
      (host-scr-put i #xFF000000))
    (nv-screen-show *nv-shown-w* *nv-shown-h*))
  nil)

(defun present-shot (path)
  (declare (type string path))
  (cond ((= *nv-open* 0) -1)
        ((= *nv-screen* 0) -2)
        ((= (host-scr-dump path) 0) 0)
        (t -2)))

(defun present-close ()
  (when (= *nv-open* 1)
    (present-pair-summary)
    (d3dkmt-nv-close *nv-kmd*)
    (when (= *nv-screen* 1) (host-scr-close))
    (setq *nv-open* 0 *nv-screen* 0 *nv-gpu* 0)
    (setf (pr-open *present*) 0))
  nil)
