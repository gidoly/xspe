;;;; sw_aliased.lisp - smoke check for #3592 step 3: unmodified XSPE_PRESENT_SW (+ sxgrv +
;;;; swgrvraster + sxspr) loaded under `--package-alias present=present-sw`, followed by
;;;; `--package-alias-clear`, src/present/iface.lisp, and src/present/iface_sw.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present-sw-aliased-test
  (:use :cl :core :present))

(in-package :present-sw-aliased-test)

(defun check (label got expected)
  (if (equal got expected)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, expected ~S" label got expected)))

;;; 1. Package & symbol isolation (zero collision between :present and :present-sw)
(let ((pkg-iface (find-package :present))
      (pkg-sw (find-package :present-sw)))
  (check "present package exists" (not (null pkg-iface)) t)
  (check "present-sw package exists" (not (null pkg-sw)) t)
  (check "present and present-sw are distinct packages" (not (eq pkg-iface pkg-sw)) t))

(check "present:present-open distinct from present-sw:present-open"
       (not (eq 'present:present-open 'present-sw:present-open)) t)
(check "present:present-open expands directly to present-sw:present-open"
       (macroexpand-1 '(present:present-open 64 64 2))
       '(present-sw:present-open 64 64 2))
(check "present:present-picture-put expands directly to present-sw:present-picture-put"
       (macroexpand-1 '(present:present-picture-put 0 #xFF00FF00))
       '(present-sw:present-picture-put 0 #xFF00FF00))
(check "present:present-raster-open expands directly to present-sw:present-raster-open"
       (macroexpand-1 '(present:present-raster-open 64 64))
       '(present-sw:present-raster-open 64 64))
(check "present:present-raster-put32 expands directly to present-sw:present-raster-put32"
       (macroexpand-1 '(present:present-raster-put32 0 #x12345678))
       '(present-sw:present-raster-put32 0 #x12345678))

;;; 2. Planner capability queries against :present-sw
(check "present-sw supports present-open"
       (present-unit-supports-p :present-sw 'present-open) t)
(check "present-sw supports present-raster-memory"
       (present-unit-supports-p :present-sw 'present-raster-memory) t)
(check "present-sw supports present-raster-open"
       (present-unit-supports-p :present-sw 'present-raster-open) t)
(check "present-sw omits present-show-image"
       (present-unit-supports-p :present-sw 'present-show-image) nil)
(check "present-sw unsupported reason for present-show-image"
       (present-unit-unsupported-reason :present-sw 'present-show-image) "no form for this")

;;; 3. Real :open and :picture smoke check through :present -> :present-sw
(check "present-open offscreen" (present-open 64 64 2) 0)
(check "pr-open set via shared *present*" (pr-open *present*) 1)
(check "present-sw::*sw-open* updated" present-sw::*sw-open* 1)
(check "present-video-mode" (present-video-mode 64 64 4 3) nil)
(check "present-poll" (present-poll) 0)
(check "present-picture 4x4" (present-picture 4 4) 1)
(dotimes (i 16)
  (present-picture-put i (wrap 32 (+ #xFF102000 i))))
(check "present-show" (present-show) nil)
(check "pr-frames after show" (pr-frames *present*) 1)
(check "present-sw::*sw-frames* after show" present-sw::*sw-frames* 1)
(check "present-show-black" (present-show-black) nil)
(check "pr-frames after show-black" (pr-frames *present*) 2)

;;; 4. Real software rasterizer (swraster.lisp) + compute rasterizer (swgrvraster.lisp + sxspr.lisp)
;;;    smoke check through :present
(check "present-sw-status through :present" (present-sw-status) nil)
(check "present-raster-open 64x64" (present-raster-open 64 64) 0)
(check "sxspr compiled 4 pipelines into present-sw" present-sw::*swg-npipes* 4)
(let ((at (present-raster-upload-begin 4 2)))
  (dotimes (i 8)
    (present-raster-put16 (+ at (* i 2)) (wrap 16 (+ #x1230 i))))
  (present-raster-upload 0 0 4 2 at))
(check "present-raster-read 4x2" (present-raster-read 0 0 4 2) 0)
(check "present-raster-get texel 0" (present-raster-get 0 2) #x1230)
(check "present-raster-get texel 5" (present-raster-get 10 2) #x1235)
(check "present-raster-flush" (present-raster-flush) 1)

;;; 5. Close through :present
(check "present-close" (present-close) nil)
(check "pr-open cleared on close" (pr-open *present*) 0)
(check "present-sw::*sw-open* cleared on close" present-sw::*sw-open* 0)

(format t "ALL PRESENT_SW_ALIASED CHECKS PASSED~%")
