;;;; swframe.lisp - the presenter where the CPU is the GPU host (XSPE_GPU=sw): pictures to the platform's screen, shown, shot.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#6102): picture, show and shot of one host. Wanted: one in vdhosts.lisp.
;;;;
;;;; The frames the rasterizer draws (swraster.lisp) and the pictures a machine makes itself go to the
;;;; platform's screen (vdhosts.lisp, tools/ctil/resolute/screen: a window, or offscreen for --shot,
;;;; --headless and <PREFIX>_PRESENT_DUMP), as on the SGX and the i915. No GPU is opened.
;;;;
;;;;   (present-open w h mode)       -> 0, or negative (the screen's: -5 a display and no window)
;;;;   (present-picture w h)         -> 1: then PRESENT-PICTURE-PUT each pixel, PRESENT-SHOW
;;;;   (present-show-black)          a black picture of the size shown last
;;;;   (present-shot path)           the picture shown last as a PPM -> 0, or negative

(in-package :present)

(defconstant +sw-pic-max+ 4194304 "2048 x 2048 pixels")

(declaim (type u8 *sw-open* *sw-screen*) (type u32 *sw-pic-w* *sw-pic-h* *sw-shown-w* *sw-shown-h*)
         (type u64 *sw-frames*))
(defparameter *sw-open* 0)
(defparameter *sw-screen* 0)
(defparameter *sw-pic-w* 0)
(defparameter *sw-pic-h* 0)
(defparameter *sw-shown-w* 640)
(defparameter *sw-shown-h* 480)
(defparameter *sw-frames* 0)

(defun present-vic-multi-reset ()
  "SW presenter stub: multi-slot VIC fallback to CPU."
  nil)

(defun present-vic-multi-has-bl-src-p ()
  "SW presenter stub: no staged BL sources."
  0)

(defun present-vic-multi-add-slot (dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim
                                   y-pitch uv-pitch src-bh vu mat-en msh blend alpha10 clo chi
                                   m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
  "SW presenter stub: multi-slot VIC fallback to CPU."
  (declare (type u64 y-ea uv-ea)
           (type u32 dx0 dy0 dw dh sx0 sy0 sw sh y-lim uv-lim y-pitch uv-pitch src-bh vu
                 mat-en msh blend alpha10 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
           (ignorable dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim y-pitch uv-pitch src-bh vu
                      mat-en msh blend alpha10 clo chi
                      m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23))
  0)

(defun present-gpu-vic-multi (p tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                              dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst)
  "SW presenter stub: multi-slot VIC fallback to CPU."
  (declare (type u64 dst-y-ea dst-uv-ea)
           (type u32 tx0 ty0 tx1 ty1 dst-y-lim dst-uv-lim dst-y-pitch dst-uv-pitch dst-bh flags
                 bg0 bg1 bg2 bg3 preserve-dst)
           (ignorable p tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                      dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst))
  0)

(defun present-nvdec-publish (p luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch)
  "SW presenter stub: no GPU-staged NVDEC cache."
  (declare (type u64 luma-ea chroma-ea)
           (type u32 luma-lim chroma-lim y-pitch uv-pitch bh ch)
           (ignorable p luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch))
  0)

(defun present-nvdec-invalidate-va (va bytes)
  "SW presenter stub: no GPU-staged NVDEC cache."
  (declare (type u64 va bytes) (ignorable va bytes))
  0)

(defun present-nvdec-invalidate-ch (ch)
  "SW presenter stub: no GPU-staged NVDEC cache."
  (declare (type u32 ch) (ignorable ch))
  nil)


(declaim (notinline present-pair-summary present-sw-raster-close present-sw-zpass-reset))
(defun present-sw-zpass-reset ()
  "reset software rasterizer ZPASS occlusion query state on presenter open/close (defined in swraster.lisp)"
  nil)

(defun present-open (width height mode)
  "the platform's screen: MODE 0 a window if there is a display, 1 a window, 2 offscreen -> 0, or negative"
  (declare (type u32 width height mode))
  (when (= *sw-open* 1)
    (return-from present-open 0))
  (let ((r (host-scr-open width height (logand mode 3))))
    (declare (type s32 r))
    (unless (= r 0)
      (return-from present-open r)))
  (setq *sw-open* 1 *sw-screen* 1 *sw-frames* 0)
  (setf (pr-open *present*) 1 (pr-frames *present*) 0)
  (present-sw-zpass-reset)
  (present-pair-reset)
  0)

(defun present-poll ()
  "1 once the window was asked to close"
  (if (= *sw-screen* 1) (if (= (host-scr-poll) 1) 1 0) 0))

(defun present-picture (width height)
  "begin a WIDTH x HEIGHT picture -> 1, or 0 when the presenter is closed or the picture is empty or too large"
  (declare (type u32 width height))
  (if (or (= *sw-open* 0) (= width 0) (= height 0) (> width 2048) (> (* width height) +sw-pic-max+))
      0
      (progn (setq *sw-pic-w* width *sw-pic-h* height)
             ;; the screen's memory for it: the window's own (an X11 SHM segment, a DIB section, a texture), which
             ;; the pixels are stored into in place (docs/window.md, "Present paths")
             (host-scr-begin width height)
             1)))

(declaim (notinline present-picture present-picture-put present-show present-show-black present-close))
(defun present-picture-put (i rgba)
  "pixel I of the picture (rows packed): R in the low byte, alpha in the top; stored in the screen's memory, in
   place (the screen resolute's inline HOST-SCR-PUT)"
  (declare (type u32 i rgba))
  (host-scr-put i (wrap 32 rgba))
  nil)

(defun present-picture-guest (ea)
  "the picture's pixels from guest memory at EA, R G B A bytes, rows packed"
  (declare (type u32 ea))
  (host-scr-put-guest 0 ea (* *sw-pic-w* *sw-pic-h*))
  nil)

;;; BY HAND (#6102): the profiling macros. Wanted: one set in src/core/gfx/common.lisp.
(defmacro maybe-prof-present (now-ns)
  (let ((in (and (find-package :lib) (find-symbol "*PROF-INITED*" :lib)))
        (en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-PRESENT" :lib))))
    (if (and in en fn)
        `(when (or (= ,in 0) (/= ,en 0))
           (,fn ,now-ns))
        (if (and en fn)
            `(when (/= ,en 0)
               (,fn ,now-ns))
            nil))))

(defmacro maybe-prof-finish-void (site form)
  (let ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-RECORD-FINISH" :lib))))
    (if (and en fn)
        `(if (/= ,en 0)
             (let ((prof-t0 (host-dev-now-ns)))
               (declare (type u64 prof-t0))
               ,form
               (let ((prof-t1 (host-dev-now-ns)))
                 (declare (type u64 prof-t1))
                 (,fn ,site (if (>= prof-t1 prof-t0) (- prof-t1 prof-t0) 0))))
             ,form)
        form)))

(defmacro maybe-prof-dispatch ()
  (let ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
        (fn (and (find-package :lib) (find-symbol "PROF-RECORD-DISPATCH" :lib))))
    (if (and en fn)
        `(when (/= ,en 0)
           (,fn 1 1 0))
        nil)))

(defmacro maybe-prof-dispatch-skip (reason)
  (let* ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
         (ca (and (find-package :lib) (find-symbol "*COUNTERS-ACTIVE*" :lib)))
         (fn (and (find-package :lib) (find-symbol "PROF-RECORD-DISPATCH-SKIP" :lib)))
         (active (cond ((and en ca) `(or (/= ,en 0) (/= ,ca 0)))
                       (en `(/= ,en 0))
                       (ca `(/= ,ca 0))
                       (t nil))))
    (if (and active fn)
        `(when ,active
           (,fn (logand ,reason 7)))
        nil)))

(defmacro maybe-prof-wait (caller &optional (form nil form-p))
  (let* ((en (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
         (ca (and (find-package :lib) (find-symbol "*COUNTERS-ACTIVE*" :lib)))
         (fn (and (find-package :lib) (find-symbol "PROF-RECORD-WAIT" :lib)))
         (active (cond ((and en ca) `(or (/= ,en 0) (/= ,ca 0)))
                       (en `(/= ,en 0))
                       (ca `(/= ,ca 0))
                       (t nil))))
    (cond
      ((and active fn form-p)
       `(if ,active
            (let ((prof-t0 (host-dev-now-ns)))
              (declare (type u64 prof-t0))
              ,form
              (let ((prof-t1 (host-dev-now-ns)))
                (declare (type u64 prof-t1))
                (,fn (logand ,caller 15) (if (>= prof-t1 prof-t0) (- prof-t1 prof-t0) 0))))
            ,form))
      ((and active fn)
       `(when ,active
          (,fn (logand ,caller 15) 0)))
      (form-p form)
      (t nil))))

(defmacro maybe-prof-phase (phase-id &body body)
  (let ((wp (and (find-package :lib) (find-symbol "WITH-PROF-PHASE" :lib))))
    (if wp
        `(,wp ((logand ,phase-id 15)) ,@body)
        `(progn ,@body))))

(defmacro maybe-prof-phase-void (phase-id &body body)
  (let ((wp (and (find-package :lib) (find-symbol "WITH-PROF-PHASE-VOID" :lib))))
    (if wp
        `(,wp ((logand ,phase-id 15)) ,@body)
        `(progn ,@body nil))))

(defun sw-screen-show (w h)
  (declare (type u32 w h))
  (setq *sw-shown-w* w *sw-shown-h* h *sw-frames* (+ *sw-frames* 1))
  (setf (pr-frames *present*) *sw-frames*)
  (frame-shown)
  (when (= *sw-screen* 1)
    (maybe-prof-phase-void 2 (maybe-prof-finish-void 3 (host-scr-show w h))))
  (maybe-prof-present 0)
  nil)

(defmacro maybe-touch-overlay-sw (w h (idx col) &body body)
  (let ((sym (and (find-package :lib) (find-symbol "TOUCH-OVERLAY-PUT" :lib))))
    (if sym `(,sym ,w ,h (,idx ,col) ,@body) nil)))

(defun present-show ()
  "the picture to the screen: its pixels are there already"
  (when (= *sw-open* 1)
    (maybe-touch-overlay-sw *sw-pic-w* *sw-pic-h* (idx col)
      (host-scr-put idx col))
    (sw-screen-show *sw-pic-w* *sw-pic-h*))
  nil)

(defun present-show-black ()
  "a black picture of the size shown last (a display turned off)"
  (when (= *sw-open* 1)
    (host-scr-begin *sw-shown-w* *sw-shown-h*)
    (dotimes (i (* *sw-shown-w* *sw-shown-h*))
      (host-scr-put i #xFF000000))
    (sw-screen-show *sw-shown-w* *sw-shown-h*))
  nil)

(defun present-shot (path)
  "the picture shown last as a PPM file at PATH -> 0, or negative"
  (declare (type string path))
  (cond ((= *sw-open* 0) -1)
        ((= *sw-screen* 0) -2)
        ((= (host-scr-dump path) 0) 0)
        (t -2)))

(defun present-pair-summary ()
  "the machine's pair's counts when the presenter closes: a pair defines it again"
  nil)
(defun present-sw-raster-close ()
  "overridden by swgrvraster.lisp to settle in-flight ring slots and reset tracker state on close"
  nil)

(defun present-compute-dispatch-indirect (p cs-handle arg-src arg-off cb-mask cb-addrs cb-sizes va-limit
                                          has-ssbo has-tex &optional (win-written 0) (sto-mask 0) (sto-written 0))
  "Stub for GPU-native compute indirect dispatch on SW presenter (falls back cleanly to 0)."
  (declare (type present p) (type u64 cs-handle arg-off va-limit)
           (type u32 arg-src cb-mask has-ssbo has-tex win-written sto-mask sto-written)
           (type (simple-array (unsigned-byte 64) (8)) cb-addrs)
           (type (simple-array (unsigned-byte 32) (8)) cb-sizes)
           (ignore p cs-handle arg-src arg-off cb-mask cb-addrs cb-sizes va-limit
                   has-ssbo has-tex win-written sto-mask sto-written))
  0)

(defun present-dispatch-indirect (p gfx cs-handle cb-mask cb-addrs cb-sizes va-limit has-ssbo has-tex
                                  &optional (win-written 0) (sto-mask 0) (sto-written 0))
  "Stub for core:gfx DISPATCH-INDIRECT on SW presenter (falls back cleanly to 0)."
  (declare (type present p) (type core:gfx gfx) (type u64 cs-handle va-limit)
           (type u32 cb-mask has-ssbo has-tex win-written sto-mask sto-written)
           (type (simple-array (unsigned-byte 64) (8)) cb-addrs)
           (type (simple-array (unsigned-byte 32) (8)) cb-sizes)
           (ignore p gfx cs-handle cb-mask cb-addrs cb-sizes va-limit
                   has-ssbo has-tex win-written sto-mask sto-written))
  0)

(defun present-write-gpu-semaphore (p addr lo hi four-words fallback-ts)
  "Stub for async GPU semaphore/timestamp write on SW presenter (falls back cleanly to 0)."
  (declare (type present p) (type u64 addr fallback-ts) (type u32 lo hi four-words)
           (ignore p addr lo hi four-words fallback-ts))
  0)

(defun present-close ()
  "the summary; the screen closed"
  (when (= *sw-open* 1)
    (present-sw-raster-close)
    (present-sw-status)
    (present-sw-zpass-reset)
    (present-pair-reset)
    (present-pair-summary)
    (when (= *sw-screen* 1) (host-scr-close))
    (setq *sw-open* 0 *sw-screen* 0)
    (setf (pr-open *present*) 0))
  nil)
