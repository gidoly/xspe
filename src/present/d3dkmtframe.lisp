;;;; d3dkmtframe.lisp - the presenter where direct Windows NVIDIA D3DKMT is the GPU host (XSPE_GPU=d3dkmt_nv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Opens the NVIDIA WDDM adapter directly through shared D3DKMT gdi32.dll thunks and NVIDIA escapes
;;;; (src/hostisa/d3dkmt/{wddm,nv}.lisp, tools/ctil/resolute/{d3dkmt,d3dkmt_nv}), queries chip/SM arch,
;;;; driver identity, VRAM and telemetry ([NVDRIVER-WIN] wddm.rs), and shows pictures on the platform's
;;;; screen (vdhosts.lisp).

(in-package :present)

(defconstant +d3dkmt-pic-max+ 2073600 "1920 x 1080")
(declaim (type u8 *d3dkmt-open* *d3dkmt-screen* *d3dkmt-gpu*)
         (type u32 *d3dkmt-pic-w* *d3dkmt-pic-h* *d3dkmt-shown-w* *d3dkmt-shown-h*
               *d3dkmt-clears* *d3dkmt-skipped* *d3dkmt-uploads*)
         (type u64 *d3dkmt-frames*))
(defparameter *d3dkmt-open* 0)
(defparameter *d3dkmt-screen* 0)
(defparameter *d3dkmt-gpu* 0)
(defparameter *d3dkmt-pic-w* 0)
(defparameter *d3dkmt-pic-h* 0)
(defparameter *d3dkmt-shown-w* 640)
(defparameter *d3dkmt-shown-h* 480)
(defparameter *d3dkmt-clears* 0)
(defparameter *d3dkmt-skipped* 0)
(defparameter *d3dkmt-uploads* 0)
(defparameter *d3dkmt-frames* 0)

;; Extra accessors for presentgen.lisp beyond vdhosts.lisp's PRESENT struct.
(defmacro pr-draws (p) (declare (ignore p)) '0)
(defmacro pr-skipped (p) (declare (ignore p)) '*d3dkmt-skipped*)
(defmacro pr-uploads (p) (declare (ignore p)) '*d3dkmt-uploads*)

(declaim (type (simple-array u32 (2073600)) *d3dkmt-pic*))
(defvar *d3dkmt-pic* (make-array 2073600 :element-type 'u32 :initial-element 0))
(defvar *d3dkmt-nv-ctx* (make-d3dkmt-nv))
(declaim (type d3dkmt-nv *d3dkmt-nv-ctx*))

(defun d3dkmt-nv-gpu-open ()
  "Open the NVIDIA WDDM adapter via D3DKMT and query identity, SM arch, VRAM and telemetry -> 1, or 0."
  (let ((g *d3dkmt-nv-ctx*))
    (when (= (d3dkmt-nv-open g) 0)
      (host-write-string "present: d3dkmt_nv: no NVIDIA WDDM adapter opened (status ")
      (host-write-hex (wrap 32 (host-d3dkmt-last-status)) 8)
      (host-write-string ")")
      (host-newline)
      (return-from d3dkmt-nv-gpu-open 0))
    (d3dkmt-nv-query-umdriverprivate g)
    (d3dkmt-nv-query-adapter-info-kmd g)
    (d3dkmt-nv-query-vram g)
    (d3dkmt-nv-query-telemetry g)
    (host-write-string "present: d3dkmt_nv: device ")
    (host-write-hex (d3dnv-vendor g) 4)
    (host-write-string ":")
    (host-write-hex (d3dnv-device g) 4)
    (host-write-string " (")
    (d3dkmt-nv-say-sm (d3dnv-sm g))
    (host-write-string ") driver ")
    (host-write-udec (d3dnv-drv-ver g))
    (host-write-string " vram ")
    (host-write-udec (floor (d3dnv-total-vram-kb g) 1024))
    (host-write-string " MiB")
    (host-newline)
    1))

(defun present-open (width height mode)
  "Open screen and D3DKMT NVIDIA adapter -> 0, or negative screen error."
  (declare (type u32 width height mode))
  (when (= *d3dkmt-open* 1)
    (return-from present-open 0))
  (let ((r (host-scr-open width height (logand mode 3))))
    (declare (type s32 r))
    (unless (= r 0)
      (return-from present-open r)))
  (setq *d3dkmt-open* 1 *d3dkmt-screen* 1 *d3dkmt-frames* 0 *d3dkmt-clears* 0 *d3dkmt-skipped* 0)
  (setf (pr-open *present*) 1 (pr-frames *present*) 0)
  (setq *d3dkmt-gpu* (d3dkmt-nv-gpu-open))
  0)

(defun present-clear (p gfx)
  "Record a clear (D3DKMT channel pushbuffer clears are not wired in this backend step yet)."
  (declare (ignore p gfx))
  (setq *d3dkmt-clears* (wrap 32 (+ *d3dkmt-clears* 1)))
  nil)

(defun present-skip (p reason)
  "Count an unlowered draw."
  (declare (type u32 reason) (ignore p reason))
  (setq *d3dkmt-skipped* (wrap 32 (+ *d3dkmt-skipped* 1)))
  nil)

(defun present-pair-summary ()
  "Print counts when closing."
  (host-write-string "present: d3dkmt_nv: gpu ")
  (host-write-string (if (= *d3dkmt-gpu* 1) "on" "off"))
  (host-write-string ", clears ") (host-write-udec *d3dkmt-clears*)
  (host-write-string ", draws skipped ") (host-write-udec *d3dkmt-skipped*)
  (host-write-string ", frames ") (host-write-udec *d3dkmt-frames*)
  (host-newline)
  nil)

(defun present-video-mode (width height aspect-w aspect-h)
  (declare (type u32 width height aspect-w aspect-h) (ignore width height aspect-w aspect-h))
  nil)

(defun present-poll ()
  (if (= *d3dkmt-screen* 1) (if (= (host-scr-poll) 1) 1 0) 0))

(defun present-picture (width height)
  (declare (type u32 width height))
  (if (or (= *d3dkmt-open* 0) (= width 0) (= height 0) (> width 1920) (> (* width height) +d3dkmt-pic-max+))
      0
      (progn (setq *d3dkmt-pic-w* width *d3dkmt-pic-h* height) 1)))

(defmacro present-picture-put (i rgba)
  `(setf (aref *d3dkmt-pic* ,i) (wrap 32 ,rgba)))

(defun present-picture-guest (ea)
  (declare (type u32 ea))
  (dotimes (i (* *d3dkmt-pic-w* *d3dkmt-pic-h*))
    (setf (aref *d3dkmt-pic* i) (mem-read 32 (wrap 32 (+ ea (* 4 i))) :le)))
  nil)

(defun d3dkmt-screen-show (w h)
  (declare (type u32 w h))
  (setq *d3dkmt-shown-w* w *d3dkmt-shown-h* h *d3dkmt-frames* (+ *d3dkmt-frames* 1))
  (setf (pr-frames *present*) *d3dkmt-frames*)
  (when (= *d3dkmt-screen* 1)
    (host-scr-show w h))
  nil)

(defun present-show ()
  (when (= *d3dkmt-open* 1)
    (host-scr-begin *d3dkmt-pic-w* *d3dkmt-pic-h*)
    (dotimes (i (* *d3dkmt-pic-w* *d3dkmt-pic-h*))
      (host-scr-put i (aref *d3dkmt-pic* i)))
    (d3dkmt-screen-show *d3dkmt-pic-w* *d3dkmt-pic-h*))
  nil)

(defun present-show-black ()
  (when (= *d3dkmt-open* 1)
    (host-scr-begin *d3dkmt-shown-w* *d3dkmt-shown-h*)
    (dotimes (i (* *d3dkmt-shown-w* *d3dkmt-shown-h*))
      (host-scr-put i #xFF000000))
    (d3dkmt-screen-show *d3dkmt-shown-w* *d3dkmt-shown-h*))
  nil)

(defun present-shot (path)
  (declare (type string path))
  (cond ((= *d3dkmt-open* 0) -1)
        ((= *d3dkmt-screen* 0) -2)
        ((= (host-scr-dump path) 0) 0)
        (t -2)))

(defun present-close ()
  (when (= *d3dkmt-open* 1)
    (present-pair-summary)
    (d3dkmt-nv-close *d3dkmt-nv-ctx*)
    (when (= *d3dkmt-screen* 1) (host-scr-close))
    (setq *d3dkmt-open* 0 *d3dkmt-screen* 0 *d3dkmt-gpu* 0)
    (setf (pr-open *present*) 0))
  nil)
